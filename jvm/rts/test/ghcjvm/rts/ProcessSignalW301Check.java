// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Set;

/**
 * W301 RTS process/signal check (INV-QUAL-007 triad for the Wave-301
 * process001-010/processT251/system001/exec_signals/executablePath/
 * topHandler01 cluster).
 *
 * <p>Regression: {@code getExecutablePath} inside the JVM answered the
 * {@code java} launcher binary (kernel {@code _NSGetExecutablePath} /
 * {@code /proc/self/exe}), so the upstream {@code executablePath} test
 * died {@code bad exit code (1)} and still succeeded after the guest
 * executable was deleted. {@code guestExecutablePath} now answers the
 * packaged program JAR (the guest argv0) and {@code null}+ENOENT once
 * it is deleted. Run with {@code -Dghcjvm.app.jar=<temp stub.jar>} so
 * the resolution is deterministic, and {@code -Dghcjvm.posi.lib} for
 * the disposition lane.
 *
 * <p>Positives: spawn resets ignored dispositions and the blocked
 * mask in the child (exec_signals shape), cwd/env replacement, fd
 * inheritance vs close_fds, chained cats (process005), SIGHUP death
 * decoding and poll caching (process009), terminate-to-SIGTERM with
 * running poll, execvpe failure errnos, SPI prior chain, RST
 * self-pipe delivery (topHandler01 shape on SIGWINCH in-process;
 * SIGINT itself runs in the {@code --sigint-child} mode below).
 * Negatives: unknown spawn flag, bad redirect fd, empty execvpe
 * path/argv, bad install spi/signo, bad cwd, too-small
 * executable-path buffer -- all fail closed.
 */
public final class ProcessSignalW301Check {
  private ProcessSignalW301Check() {}

  private static int failures;
  private static final boolean MAC =
      System.getProperty("os.name", "").startsWith("Mac");
  private static final int WINCH = 28;
  private static final int USR1 = MAC ? 30 : 10;

  private static void ck(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (!ok) {
      failures++;
    }
  }

  @SuppressWarnings("restricted")
  private static Addr seg(long n) {
    return Addr.box(new NativeSegment(n), 0L);
  }

  @SuppressWarnings("restricted")
  private static Addr cstr(String s) {
    byte[] b = (s + "\0").getBytes(StandardCharsets.UTF_8);
    Addr a = seg(b.length);
    java.lang.foreign.MemorySegment m = MallocOps.toNativeAddress(a).reinterpret(b.length);
    for (int i = 0; i < b.length; i++) {
      m.set(ValueLayout.JAVA_BYTE, i, b[i]);
    }
    return a;
  }

  private static Addr ptrArray(String... elems) {
    Addr a = seg((elems.length + 1) * 8L);
    for (int i = 0; i < elems.length; i++) {
      NativePointerStoreOps.writeAddrOffAt(a, (long) i * 8L, cstr(elems[i]));
    }
    NativePointerStoreOps.writeAddrOffAt(a, (long) elems.length * 8L, Addr.nullAddr());
    return a;
  }

  private static int segInt(Addr a) {
    return ((NativeSegment) a.owner).segment().get(ValueLayout.JAVA_INT, a.token);
  }

  private static void setSegInt(Addr a, int v) {
    ((NativeSegment) a.owner).segment().set(ValueLayout.JAVA_INT, a.token, v);
  }

  @SuppressWarnings("restricted")
  private static String readAll(int rfd) {
    Addr buf = seg(8192);
    java.lang.foreign.MemorySegment bm = MallocOps.toNativeAddress(buf).reinterpret(8192);
    StringBuilder sb = new StringBuilder();
    long n;
    while ((n = PosixFdOps.read(rfd, buf, 8192L)) > 0) {
      for (long i = 0; i < n; i++) {
        sb.append((char) bm.get(ValueLayout.JAVA_BYTE, i));
      }
    }
    PosixFdOps.close(rfd);
    return sb.toString();
  }

  private static int interact(String script, long flags, Addr cwd, Addr env,
      String[] out, int[] ec, long[] handleOut) {
    Addr in = seg(4);
    Addr o = seg(4);
    Addr err = seg(4);
    Addr fail = seg(8);
    int h = PosixSpawnOps.runInteractiveProcess(
        ptrArray("/bin/sh", "-c", script), cwd, env, -1L, -1L, -1L, in, o, err,
        Addr.nullAddr(), Addr.nullAddr(), flags, fail);
    handleOut[0] = h;
    if (h < 0) {
      ec[0] = -99;
      return h;
    }
    int wfd = segInt(in);
    int rfd = segInt(o);
    int efd = segInt(err);
    PosixFdOps.close(wfd);
    out[0] = readAll(rfd);
    if (efd >= 3) {
      out[0] = out[0] + "|ERR:" + readAll(efd);
    }
    ec[0] = DirectoryAndProcessOps.waitForProcess(h);
    return h;
  }

  private static int[] pipe() {
    Addr p = seg(8);
    if (PosixFdOps.pipe2(p, (long) PosixOpenFlags.O_CLOEXEC) != 0) {
      throw new IllegalStateException("pipe2 failed");
    }
    return new int[] {segInt(p),
        ((NativeSegment) p.owner).segment().get(ValueLayout.JAVA_INT, p.token + 4)};
  }

  private static void selectAll() {
    NativeBootstrap.selectNativeCritical();
    NativeBootstrap.selectNativeAuxiliary();
    SignalTerminal.selectNativeProfile();
    PosixSignalOps.selectNativeProfile();
  }

  private static int sigintChild(boolean twice) throws Exception {
    selectAll();
    long prior = SignalInstallOps.installNullMask(
        2L, SignalHandlerStore.STG_SIG_RST, Addr.nullAddr());
    int pipeFd = PosixSignalOps.pipeReadFd();
    long self = ProcessHandle.current().pid();
    int krc = PosixPidOps.kill(self, 2L);
    Addr buf = seg(16);
    long got = -2;
    for (int i = 0; i < 500 && got <= 0; i++) {
      got = PosixFdOps.read(pipeFd, buf, 16L);
      if (got <= 0) {
        Thread.sleep(10L);
      }
    }
    boolean byteOk = got > 0
        && ((NativeSegment) buf.owner).segment().get(ValueLayout.JAVA_BYTE, buf.token) == 2;
    System.out.println("sigint-ok prior=" + prior + " kill=" + krc + " byte=" + byteOk);
    if (!byteOk) {
      return 1;
    }
    if (twice) {
      // RST is one-shot: the disposition fell back to SIG_DFL, so a
      // second SIGINT kills this process instead of returning here.
      PosixPidOps.kill(self, 2L);
      Thread.sleep(500L);
      System.out.println("STILL-ALIVE");
      return 3;
    }
    return 0;
  }

  public static void main(String[] args) throws Throwable {
    if (args.length > 0 && args[0].equals("--sigint-child")) {
      System.exit(sigintChild(args.length > 1 && args[1].equals("--twice")));
    }
    selectAll();
    String[] out = new String[1];
    int[] ec = new int[1];
    long[] h = new long[1];

    // --- executablePath regression (guest path, not the java binary) ---
    String appJar = System.getProperty(JarMain.APP_JAR_PROPERTY);
    Path stub = appJar == null ? null : Path.of(appJar);
    boolean haveStub = stub != null && Files.isRegularFile(stub);
    String guest = DirectoryAndProcessOps.guestExecutablePath();
    String stubReal = haveStub ? stub.toRealPath().toString() : null;
    ck("reg-executablePath-guest", haveStub && stubReal.equals(guest)
        && guest != null && !guest.endsWith("/bin/java"), "guest=" + guest);
    { // buffer leg: too-small, then exact fit
      Addr ebuf = seg(8192);
      Addr esz = seg(4);
      setSegInt(esz, 4);
      int rcSmall = DirectoryAndProcessOps.writeExecutablePath(ebuf, esz);
      int need = segInt(esz);
      setSegInt(esz, need);
      int rcFit = DirectoryAndProcessOps.writeExecutablePath(ebuf, esz);
      String written = rcFit == 0
          ? ((NativeSegment) ebuf.owner).segment().getString(ebuf.token, StandardCharsets.UTF_8)
          : "?";
      ck("pos-executablePath-buffer", haveStub && rcSmall == -1
          && need == stubReal.getBytes(StandardCharsets.UTF_8).length + 1
          && rcFit == 0 && stubReal.equals(written),
          "small=" + rcSmall + " need=" + need + " fit=" + rcFit + " written=" + written);
    }

    // --- exec_signals shape: child dispositions + mask reset ---
    int priorIgn = PosixSignalOps.install(WINCH, SignalHandlerStore.STG_SIG_IGN);
    {
      Addr set = seg(PosixTermOps.sigsetBytes());
      Addr old = seg(PosixTermOps.sigsetBytes());
      PosixTermOps.sigemptyset(set);
      PosixTermOps.sigaddset(set, USR1);
      PosixTermOps.sigprocmask(PosixTermOps.sigBlock(), set, old);
    }
    // str(SIG_DFL) varies across Python versions. Check the signal state in
    // the child, then change each condition separately as a negative control.
    String sigScript = """
        python3 -c 'import signal, sys
        def is_reset():
            return (signal.getsignal(signal.SIGWINCH) is signal.SIG_DFL
                    and not signal.pthread_sigmask(signal.SIG_BLOCK, []))
        inherited = is_reset()
        signal.signal(signal.SIGWINCH, signal.SIG_IGN)
        ignored = is_reset()
        signal.signal(signal.SIGWINCH, signal.SIG_DFL)
        signal.pthread_sigmask(signal.SIG_BLOCK, [signal.SIGUSR1])
        blocked = is_reset()
        sys.stdout.write(f"{inherited}|{ignored}|{blocked}")'
        """;
    interact(sigScript, 0L, Addr.nullAddr(), Addr.nullAddr(), out, ec, h);
    ck("pos-sigdef-sigmask-child", ec[0] == 0 && priorIgn == SignalHandlerStore.STG_SIG_DFL
        && out[0].startsWith("True|"), out[0]);
    ck("neg-sigdef-sigmask-predicate", "True|False|False|ERR:".equals(out[0]), out[0]);
    {
      Addr empty = seg(PosixTermOps.sigsetBytes());
      PosixTermOps.sigemptyset(empty);
      PosixTermOps.sigprocmask(PosixTermOps.sigSetmask(), empty, Addr.nullAddr());
    }
    int priorDfl = PosixSignalOps.install(WINCH, SignalHandlerStore.STG_SIG_DFL);
    ck("pos-install-prior-chain", priorDfl == SignalHandlerStore.STG_SIG_IGN,
        "priorDfl=" + priorDfl);

    // --- cwd + env replacement ---
    Path dir = Files.createTempDirectory("w301cwd");
    interact("pwd; printf X", 0L, cstr(dir.toString()), Addr.nullAddr(), out, ec, h);
    ck("pos-cwd", ec[0] == 0 && out[0].contains(dir.toRealPath().toString()), out[0]);
    interact("python3 -c 'import os,sys; sys.stdout.write(os.environ.get(\"W301X\",\"-\")"
        + "+\"|\"+str(\"HOME\" in os.environ)+\"|\"+str(\"PATH\" in os.environ))'",
        0L, Addr.nullAddr(), ptrArray("W301X=hello301"), out, ec, h);
    ck("pos-env-replace", ec[0] == 0 && out[0].startsWith("hello301|False|False"), out[0]);

    // --- fd inheritance vs close_fds (process007 shape) ---
    Path dat = dir.resolve("dat.txt");
    Files.writeString(dat, "fd301data\n");
    int fd = PosixFdOps.open(cstr(dat.toString()), (long) PosixOpenFlags.O_RDONLY, 0L);
    Addr in = seg(4);
    Addr o = seg(4);
    Addr err = seg(4);
    Addr fail = seg(8);
    int hh = PosixSpawnOps.runInteractiveProcess(ptrArray("python3", "-c",
        "import os,sys; sys.stdout.write(os.read(" + fd + ",100).decode())"),
        Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L, in, o, err,
        Addr.nullAddr(), Addr.nullAddr(), 0L, fail);
    String dout = hh > 0 ? readAll(segInt(o)) : "spawnfail";
    int dec = hh > 0 ? DirectoryAndProcessOps.waitForProcess(hh) : -99;
    ck("pos-fd-inherit", hh > 0 && "fd301data\n".equals(dout) && dec == 0,
        "h=" + hh + " out=" + dout + " ec=" + dec + " fd=" + fd);
    int hh2 = PosixSpawnOps.runInteractiveProcess(ptrArray("python3", "-c",
        "import os,sys;\ntry:\n os.read(" + fd + ",100); sys.stdout.write('OPEN')\n"
        + "except OSError:\n sys.stdout.write('CLOSED')"),
        Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L, in, o, err,
        Addr.nullAddr(), Addr.nullAddr(), 0x1L, fail);
    String dout2 = hh2 > 0 ? readAll(segInt(o)) : "spawnfail";
    int dec2 = hh2 > 0 ? DirectoryAndProcessOps.waitForProcess(hh2) : -99;
    ck("pos-closefds", hh2 > 0 && dout2.contains("CLOSED") && dec2 == 0,
        "h=" + hh2 + " out=" + dout2 + " ec=" + dec2);
    if (fd >= 0) {
      PosixFdOps.close(fd);
    }

    // --- chained cats (process005 shape) ---
    int[] pIn = pipe();
    int[] pMid = pipe();
    int[] pOut = pipe();
    long catA = DirectoryAndProcessOps.spawnProcessFdFlags(new String[] {"cat"}, null,
        pIn[0], pMid[1], -1, null, false, false, false,
        Set.of(pIn[0], pIn[1], pMid[0], pMid[1]));
    PosixFdOps.close(pMid[1]);
    long catB = DirectoryAndProcessOps.spawnProcessFdFlags(new String[] {"cat"}, null,
        pMid[0], pOut[1], -1, null, false, false, false,
        Set.of(pMid[0], pOut[0], pOut[1]));
    PosixFdOps.close(pMid[0]);
    PosixFdOps.close(pOut[1]);
    PosixFdOps.write(pIn[1], cstr("testing301\n"), 11L);
    PosixFdOps.close(pIn[1]);
    PosixFdOps.close(pIn[0]);
    String mout = catA > 0 && catB > 0 ? readAll(pOut[0]) : "spawnfail";
    int eA = catA > 0 ? DirectoryAndProcessOps.waitForProcess(catA) : -99;
    int eB = catB > 0 ? DirectoryAndProcessOps.waitForProcess(catB) : -99;
    ck("pos-chain-cats", "testing301\n".equals(mout) && eA == 0 && eB == 0,
        "out=" + mout + " eA=" + eA + " eB=" + eB);

    // --- exit decoding: SIGHUP death, poll cache, terminate (process009) ---
    interact("kill -1 $$", 0L, Addr.nullAddr(), Addr.nullAddr(), out, ec, h);
    int poll1 = DirectoryAndProcessOps.getProcessExitCode(h[0]);
    ck("pos-sighup-decode", ec[0] == -1 && poll1 == -1, "ec=" + ec[0] + " poll=" + poll1);
    interact("exit 3", 0L, Addr.nullAddr(), Addr.nullAddr(), out, ec, h);
    ck("pos-exit3", ec[0] == 3, "ec=" + ec[0]);
    long sl = DirectoryAndProcessOps.spawnProcess(new String[] {"sleep", "5"}, null);
    int pollRun = DirectoryAndProcessOps.getProcessExitCode(sl);
    int termRc = DirectoryAndProcessOps.terminateProcess(sl);
    int waitSl = sl > 0 ? DirectoryAndProcessOps.waitForProcess(sl) : -99;
    ck("pos-terminate-sigterm", sl > 0
        && pollRun == DirectoryAndProcessOps.PROCESS_RUNNING && termRc == 0 && waitSl == -15,
        "poll=" + pollRun + " term=" + termRc + " wait=" + waitSl);
    long pg = DirectoryAndProcessOps.getProcessGroupIDOfPid(ProcessHandle.current().pid());
    int krc = PosixSignalSendOps.killpg(pg, 0L);
    ck("pos-killpg-probe", pg > 0 && krc == 0, "pgid=" + pg + " rc=" + krc);

    // --- topHandler01 shape in-process: RST delivery to the self-pipe ---
    SignalInstallOps.installNullMask(WINCH, SignalHandlerStore.STG_SIG_RST, Addr.nullAddr());
    int pipeFd = PosixSignalOps.pipeReadFd();
    int rrc = PosixSignalSendOps.raise(WINCH);
    Addr rbuf = seg(16);
    long got = -2;
    for (int i = 0; i < 100 && got <= 0; i++) {
      got = PosixFdOps.read(pipeFd, rbuf, 16L);
      if (got <= 0) {
        Thread.sleep(10L);
      }
    }
    boolean byteOk = got > 0
        && ((NativeSegment) rbuf.owner).segment().get(ValueLayout.JAVA_BYTE, rbuf.token)
            == (byte) WINCH;
    ck("pos-tophandler-rst-pipe", rrc == 0 && byteOk, "raise=" + rrc + " got=" + got);
    SignalInstallOps.installNullMask(WINCH, SignalHandlerStore.STG_SIG_DFL, Addr.nullAddr());

    // --- negatives: fail closed ---
    Addr f2 = seg(8);
    int hf = PosixSpawnOps.runInteractiveProcess(ptrArray("/non/existent301"),
        Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L, seg(4), seg(4), seg(4),
        Addr.nullAddr(), Addr.nullAddr(), 0L, f2);
    ck("neg-spawn-enoent", hf == -1 && DeviceErrno.get() == 2,
        "h=" + hf + " errno=" + DeviceErrno.get());
    int hFlag = PosixSpawnOps.runInteractiveProcess(ptrArray("/bin/true"),
        Addr.nullAddr(), Addr.nullAddr(), -1L, -1L, -1L, seg(4), seg(4), seg(4),
        Addr.nullAddr(), Addr.nullAddr(), 0x40L, seg(8));
    ck("neg-unknown-flag", hFlag == -1, "h=" + hFlag);
    int hFd = PosixSpawnOps.runInteractiveProcess(ptrArray("/bin/true"),
        Addr.nullAddr(), Addr.nullAddr(), -99L, -1L, -1L, seg(4), seg(4), seg(4),
        Addr.nullAddr(), Addr.nullAddr(), 0L, seg(8));
    ck("neg-bad-fd", hFd == -1, "h=" + hFd);
    int erc = PosixExecOps.execvpe(cstr("/nonexistent301/zzz"),
        ptrArray("/nonexistent301/zzz"), ptrArray("A=1"));
    ck("neg-execvpe-enoent", erc == -1 && DeviceErrno.get() == 2,
        "rc=" + erc + " errno=" + DeviceErrno.get());
    int ercEmpty = PosixExecOps.execvpe(cstr(""), ptrArray("x"), ptrArray("A=1"));
    ck("neg-execvpe-empty-path", ercEmpty == -1 && DeviceErrno.get() == 2,
        "rc=" + ercEmpty + " errno=" + DeviceErrno.get());
    int ercNoArgv = PosixExecOps.execvpe(cstr("/bin/true"), ptrArray(), ptrArray("A=1"));
    ck("neg-execvpe-empty-argv", ercNoArgv == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "rc=" + ercNoArgv + " errno=" + DeviceErrno.get());
    boolean refused = false;
    try {
      SignalInstallOps.installNullMask(WINCH, 99L, Addr.nullAddr());
    } catch (IllegalStateException e) {
      refused = true;
    }
    ck("neg-install-badspi", refused, "");
    refused = false;
    try {
      SignalInstallOps.installNullMask(1L << 40, -1L, Addr.nullAddr());
    } catch (IllegalStateException e) {
      refused = true;
    }
    ck("neg-install-badsig", refused, "");
    long wc1 = DirectoryAndProcessOps.spawnProcess(new String[] {"/bin/true"}, "/nonexistent301dir");
    int we1 = DeviceErrno.get();
    Path regf = Files.createTempFile("w301f", ".txt");
    long wc2 = DirectoryAndProcessOps.spawnProcess(new String[] {"/bin/true"}, regf.toString());
    int we2 = DeviceErrno.get();
    ck("neg-badcwd", wc1 == -1 && we1 == 2 && wc2 == -1 && we2 == 20,
        "e1=" + we1 + " e2=" + we2);

    // --- executablePath after-delete regression leg (last: deletes stub) ---
    if (haveStub) {
      Files.delete(stub);
      String after = DirectoryAndProcessOps.guestExecutablePath();
      int afterErrno = DeviceErrno.get();
      Addr ebuf = seg(64);
      Addr esz = seg(4);
      setSegInt(esz, 64);
      int rcAfter = DirectoryAndProcessOps.writeExecutablePath(ebuf, esz);
      ck("reg-executablePath-deleted", after == null && afterErrno == 2
          && rcAfter == -1 && segInt(esz) == 0,
          "after=" + after + " errno=" + afterErrno + " rc=" + rcAfter);
    } else {
      ck("reg-executablePath-deleted", false, "no stub property configured");
    }

    System.out.println("failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("w301-check PASS");
  }
}
