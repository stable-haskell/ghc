// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * W303 triad for topHandler01 (bad stdout) + exec_signals (bad exit 1):
 * regression = uncaught IOError rendered bare type name only, and execve
 * leaked the RTS blocked mask / RTS-recorded SIG_IGN into the new image;
 * positive = IOError Show shape and exec signal reset/restore around a
 * failed exec; negative = unmaterialized/unknown IOError falls back bare,
 * bad SPI refused, invalid waitpid lanes fail EINVAL inline.
 */
public final class TopHandlerSigW303Check {
  private TopHandlerSigW303Check() {}

  private static int passed, failed;

  private interface Case { void run() throws Throwable; }

  public static void main(String[] args) throws Throwable {
    run("regression.ioerror-show", TopHandlerSigW303Check::ioErrorShow);
    run("positive.ioerror-filename", TopHandlerSigW303Check::ioErrorFilename);
    run("positive.errorcall-materialized", TopHandlerSigW303Check::errorCall);
    run("negative.ioerror-unmaterialized-bare", TopHandlerSigW303Check::ioErrorBare);
    run("negative.store-bad-spi", TopHandlerSigW303Check::badSpi);
    run("negative.waitpid-invalid-lanes", TopHandlerSigW303Check::waitpidNegatives);
    PosixSignalOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    PosixExecOps.selectNativeProfile();
    run("regression.exec-signal-reset", TopHandlerSigW303Check::execReset);
    run("positive.failed-exec-preserves-state", TopHandlerSigW303Check::failedExecPreserves);
    System.out.println("w303 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
    System.out.println("w303 PASS");
  }

  private static void run(String n, Case c) {
    try { c.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }

  private static void req(boolean c, String d) {
    if (!c) throw new AssertionError(d);
  }

  private static Info info(String name, int tag) {
    return Info.constructor(name, tag, new byte[0]);
  }

  private static Con nothing() {
    return new Con.C0(info("ghc-internal:GHC.Internal.Types.Maybe.Nothing", 0));
  }

  private static Con just(Object payload) {
    return new Con.R1(info("ghc-internal:GHC.Internal.Types.Maybe.Just", 1), payload);
  }

  private static Con ioError(Object iot, Object loc, Object desc, Object fn) {
    Info ioInfo = info("ghc-internal:GHC.Internal.IO.Exception.IOError", 1);
    return new Con.R6(ioInfo, nothing(), iot, loc, desc, nothing(), fn);
  }

  private static Con noSuchThing() {
    return new Con.C0(info("ghc-internal:GHC.Internal.IO.Exception.IOErrorType.NoSuchThing", 1));
  }

  private static void ioErrorShow() {
    Con e = ioError(noSuchThing(), "openFile", "detail-x", nothing());
    String got = TopHandler.report("prog", e);
    String want = "prog: Uncaught exception "
        + "ghc-internal:GHC.Internal.IO.Exception.IOError:\n\n"
        + "openFile: does not exist (detail-x)\n";
    req(want.equals(got), "got=<" + got + "> want=<" + want + ">");
  }

  private static void ioErrorFilename() {
    Con e = ioError(noSuchThing(), "", "", just("/no/such/file"));
    String got = TopHandler.report("prog", e);
    req(got.contains("\n\n/no/such/file: does not exist\n"), "got=<" + got + ">");
  }

  private static void errorCall() {
    Con e = new Con.R1(
        info("ghc-internal:GHC.Internal.Exception.ErrorCall", 1), "boom303");
    String got = TopHandler.report("prog", e);
    req(got.contains("ErrorCall:\n\nboom303\n"), "got=<" + got + ">");
  }

  private static void ioErrorBare() {
    // loc unmaterialized (a bare thunk object) -> prior bare-typename behavior.
    Con e = ioError(noSuchThing(), new Object(), "detail", nothing());
    String got = TopHandler.report("prog", e);
    req(got.equals("prog: Uncaught exception "
        + "ghc-internal:GHC.Internal.IO.Exception.IOError\n"), "got=<" + got + ">");
  }

  private static void badSpi() {
    try {
      SignalHandlerStore.signiWithSpi(99);
      throw new AssertionError("did not refuse");
    } catch (IllegalStateException ex) {
      req(ex.getMessage() != null && ex.getMessage().startsWith("REFUSED:"), "msg=" + ex.getMessage());
    }
  }

  private static void waitpidNegatives() {
    Fiber f = new Fiber(1000L, 1000, false);
    DeviceErrno.set(77);
    req(ProcessWaitOps.waitpid(f, 0L, Addr.nullAddr(), 1L) == Abi.CONTINUE
        && f.w[0] == -1 && DeviceErrno.get() == DeviceErrno.EINVAL, "pid0 not EINVAL");
    DeviceErrno.set(77);
    req(ProcessWaitOps.waitpid(f, 5L, Addr.nullAddr(), 0x40L) == Abi.CONTINUE
        && f.w[0] == -1 && DeviceErrno.get() == DeviceErrno.EINVAL, "badopt not EINVAL");
    DeviceErrno.set(77);
    req(ProcessWaitOps.waitForProcess(f, 0L, Addr.nullAddr()) == Abi.CONTINUE
        && f.w[0] == -1 && DeviceErrno.get() == DeviceErrno.EBADF, "handle0 not EBADF");
  }

  private static int scratchSig() {
    return System.getProperty("os.name", "").startsWith("Mac") ? 31 : 35;
  }

  private static void blockSig(int sig) throws Throwable {
    int bytes = PosixTermOps.sigsetBytes();
    try (NativeSegment set = new NativeSegment(bytes); NativeSegment old = new NativeSegment(bytes)) {
      req(PosixTermOps.sigemptyset(set.addr(0)) == 0, "sigemptyset");
      req(PosixTermOps.sigaddset(set.addr(0), sig) == 0, "sigaddset");
      req(PosixTermOps.sigprocmask(PosixTermOps.sigBlock(), set.addr(0), old.addr(0)) == 0, "block");
    }
  }

  private static void unblockSig(int sig) throws Throwable {
    int bytes = PosixTermOps.sigsetBytes();
    try (NativeSegment set = new NativeSegment(bytes)) {
      req(PosixTermOps.sigemptyset(set.addr(0)) == 0, "sigemptyset");
      req(PosixTermOps.sigaddset(set.addr(0), sig) == 0, "sigaddset");
      // SIG_UNBLOCK is SIG_BLOCK+1 on both pinned profiles (Darwin 2, Linux 1).
      req(PosixTermOps.sigprocmask(PosixTermOps.sigBlock() + 1, set.addr(0), null) == 0, "unblock");
    }
  }

  private static boolean scratchBlocked(int sig) {
    byte[] snap = PosixSignalOps.maskSnapshot();
    return sig < snap.length && snap[sig] != 0;
  }

  private static void execReset() throws Throwable {
    int sig = scratchSig();
    int[] before = PosixSignalOps.describe(sig);
    if (before[0] == PosixSignalOps.KIND_IGN) {
      PosixSignalOps.restoreDisposition(sig, PosixSignalOps.KIND_DFL, 0);
    }
    SignalHandlerStore.record(sig, SignalHandlerStore.STG_SIG_IGN);
    PosixSignalOps.install(sig, SignalHandlerStore.STG_SIG_IGN);
    blockSig(sig);
    try {
      try (PosixExecOps.ExecSignalReset reset = PosixExecOps.prepareSignalsForExec()) {
        req(reset.isActive(), "reset inert with native profiles selected");
        req(!scratchBlocked(sig), "scratch sig still blocked after prepare");
        req(PosixSignalOps.describe(sig)[0] == PosixSignalOps.KIND_DFL,
            "RTS-recorded IGN not reset to DFL for exec");
      }
      req(scratchBlocked(sig), "mask not restored after close");
      req(PosixSignalOps.describe(sig)[0] == PosixSignalOps.KIND_IGN, "IGN not restored");
    } finally {
      unblockSig(sig);
      PosixSignalOps.restoreDisposition(sig, PosixSignalOps.KIND_DFL, 0);
      SignalHandlerStore.record(sig, SignalHandlerStore.STG_SIG_DFL);
    }
  }

  private static void failedExecPreserves() throws Throwable {
    int sig = scratchSig();
    SignalHandlerStore.record(sig, SignalHandlerStore.STG_SIG_IGN);
    PosixSignalOps.install(sig, SignalHandlerStore.STG_SIG_IGN);
    blockSig(sig);
    try {
      Path absent = Files.createTempDirectory("w303").resolve("absent-prog303");
      NativeSegment seg = new NativeSegment(8192);
      try {
        Addr path = put(seg, 64, absent.toString());
        Addr argv = seg.addr(2048);
        NativePointerStoreOps.writeAddrOff(argv, 0, put(seg, 512, absent.toString()));
        NativePointerStoreOps.writeAddrOff(argv, 1, Addr.nullAddr());
        Addr env = seg.addr(3072);
        NativePointerStoreOps.writeAddrOff(env, 0, put(seg, 1024, "X=1"));
        NativePointerStoreOps.writeAddrOff(env, 1, Addr.nullAddr());
        int rc = PosixExecOps.execve(path, argv, env);
        req(rc == -1 && DeviceErrno.get() == 2, "rc=" + rc + " errno=" + DeviceErrno.get());
      } finally {
        seg.close();
      }
      req(scratchBlocked(sig), "failed exec leaked cleared mask into parent");
      req(PosixSignalOps.describe(sig)[0] == PosixSignalOps.KIND_IGN,
          "failed exec leaked DFL into parent");
    } finally {
      unblockSig(sig);
      PosixSignalOps.restoreDisposition(sig, PosixSignalOps.KIND_DFL, 0);
      SignalHandlerStore.record(sig, SignalHandlerStore.STG_SIG_DFL);
    }
  }

  private static Addr put(NativeSegment seg, long off, String s) {
    byte[] b = s.getBytes(StandardCharsets.UTF_8);
    for (int i = 0; i < b.length; i++) seg.setByte(off + i, b[i]);
    seg.setByte(off + b.length, (byte) 0);
    return seg.addr(off);
  }
}
