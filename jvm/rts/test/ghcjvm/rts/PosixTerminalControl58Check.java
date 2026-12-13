// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused triad for {@link PosixTerminalControlOps} (slot tty58).
 * Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.PosixTerminalControl58Check}. Integrator-run.
 * <ul>
 * <li>Regression: tcgetpgrp/tcsetpgrp/tcflow/tcflush/tcsendbreak had
 *   no owning RTS leg and refused in production lowering.
 * <li>Positive: on a self-owned disposable pty pair only (never the
 *   host tty), tcflow/tcflush/tcsendbreak succeed with the errno
 *   cell preserved, and tcgetpgrp never fabricates a group id.
 * <li>Negative: fd -1 and a just-closed slave fd answer -1/EBADF
 *   for every leg; non-LP64/unknown/null profiles refuse.
 * </ul>
 */
public final class PosixTerminalControl58Check {
  private PosixTerminalControl58Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static String refusedMessage(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      String msg = e.getMessage();
      return msg != null && msg.startsWith("REFUSED") ? msg : "WRONG REFUSAL: " + msg;
    } catch (Throwable t) {
      return "WRONG THROWABLE: " + t;
    }
    return null;
  }

  private static final boolean DARWIN = System.getProperty("os.name").startsWith("Mac");
  private static final int TCOON = DARWIN ? 2 : 1;
  private static final int TCIOFLUSH = DARWIN ? 3 : 2;

  public static void main(String[] args) {
    profileRows();
    PosixFdOps.selectNativeProfile();
    invalidFdRows();
    disposablePtyRows();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-terminal-control58-cases " + passed);
  }

  private static void profileRows() {
    check("profile.darwin64",
        PosixTerminalControlOps.profileFor("Mac OS X", "x86_64").equals("darwin64"), "");
    check("profile.linux64",
        PosixTerminalControlOps.profileFor("Linux", "aarch64").equals("linux64"), "");
    String win = refusedMessage(() -> PosixTerminalControlOps.profileFor("Windows 11", "amd64"));
    check("profile.windows-refused", win != null && win.contains("no pinned LP64"), String.valueOf(win));
    String i386 = refusedMessage(() -> PosixTerminalControlOps.profileFor("Linux", "x86"));
    check("profile.32bit-refused", i386 != null && i386.contains("no pinned LP64"), String.valueOf(i386));
    String nul = refusedMessage(() -> PosixTerminalControlOps.profileFor(null, "amd64"));
    check("profile.null-refused", nul != null && nul.contains("null os/arch"), String.valueOf(nul));
  }

  private static boolean nativeReady(String row) {
    try {
      PosixFdOps.requireNativeAccess();
      return PosixTerminalControlOps.allBound();
    } catch (IllegalStateException e) {
      check(row + ".refused-cleanly", e.getMessage() != null
          && e.getMessage().startsWith("REFUSED"), String.valueOf(e.getMessage()));
      return false;
    }
  }

  private static void invalidFdRows() {
    if (!nativeReady("invalidfd")) {
      return;
    }
    check("invalidfd.all-bound", PosixTerminalControlOps.allBound(), "unbound symbol");
    // fd -1 is never a real descriptor on either pinned profile.
    expectEbadf("tcgetpgrp", () -> PosixTerminalControlOps.tcgetpgrp(-1));
    expectEbadf("tcsetpgrp", () -> PosixTerminalControlOps.tcsetpgrp(-1, 0));
    expectEbadf("tcflow", () -> PosixTerminalControlOps.tcflow(-1, TCOON));
    expectEbadf("tcflush", () -> PosixTerminalControlOps.tcflush(-1, TCIOFLUSH));
    expectEbadf("tcsendbreak", () -> PosixTerminalControlOps.tcsendbreak(-1, 0));
  }

  private static void expectEbadf(String name, java.util.function.IntSupplier call) {
    DeviceErrno.set(DeviceErrno.EINVAL);
    int rc = call.getAsInt();
    check("invalidfd." + name + "-ebadf", rc == -1
        && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + rc + " errno=" + DeviceErrno.get());
  }

  private static void disposablePtyRows() {
    if (!nativeReady("pty")) {
      return;
    }
    int master;
    int slave;
    try (NativeSegment mSeg = new NativeSegment(4);
        NativeSegment sSeg = new NativeSegment(4)) {
      int rc = PosixTermOps.openpty(mSeg.addr(0), sSeg.addr(0),
          Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr());
      if (rc != 0) {
        check("pty.openpty", false, "rc=" + rc + " errno=" + DeviceErrno.get());
        return;
      }
      master = mSeg.getInt(0);
      slave = sSeg.getInt(0);
      check("pty.openpty", master >= 0 && slave >= 0 && master != slave,
          "master=" + master + " slave=" + slave);
      DeviceErrno.set(DeviceErrno.EBADF);
      check("pty.tcflow-tcoon", PosixTerminalControlOps.tcflow(slave, TCOON) == 0
          && DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
      check("pty.tcflush-tcioflush", PosixTerminalControlOps.tcflush(slave, TCIOFLUSH) == 0
          && DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
      check("pty.tcsendbreak-zero", PosixTerminalControlOps.tcsendbreak(slave, 0) == 0
          && DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
      DeviceErrno.set(DeviceErrno.EINVAL);
      int pgrp = PosixTerminalControlOps.tcgetpgrp(slave);
      // A fresh pty is no session's controlling terminal: either a
      // real id (cell preserved) or -1/ENOTTY, never a fabrication.
      check("pty.tcgetpgrp-honest", pgrp >= 0
          ? DeviceErrno.get() == DeviceErrno.EINVAL
          : DeviceErrno.get() == DeviceErrno.ENOTTY,
          "pgrp=" + pgrp + " errno=" + DeviceErrno.get());
    }
    // Just-closed slave: EBADF from the kernel, on our own fd only.
    PosixFdOps.close(slave);
    DeviceErrno.set(DeviceErrno.EINVAL);
    int rc = PosixTerminalControlOps.tcflush(slave, TCIOFLUSH);
    check("pty.closed-slave-ebadf", rc == -1
        && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + rc + " errno=" + DeviceErrno.get());
    PosixFdOps.close(master);
  }
}
