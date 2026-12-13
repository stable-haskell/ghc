// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Temp-only PosixTerminalNameOps triad (termname59): regression closed-fd
 * NULL+EBADF; positive real pty ptsname/ttyname agreement and ctermid
 * null-buffer plus caller-buffer identity; negative null Java Addr,
 * closed owner, and undersized buffer fail closed. */
public final class PosixTerminalName59Check {
  private PosixTerminalName59Check() {}

  private static void check(boolean ok, String msg) {
    if (!ok) {
      throw new AssertionError("FAIL: " + msg);
    }
  }

  private static void expectRefuse(String msg, Runnable body) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"),
          msg + ": REFUSED expected, got: " + e.getMessage());
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal, call succeeded");
  }

  /** Bounded guest-string read over an owned segment (NUL-terminated). */
  private static String stringOf(Addr a) {
    check(a != null && a.owner instanceof NativeSegment, "name Addr has native owner");
    NativeSegment seg = (NativeSegment) a.owner;
    StringBuilder sb = new StringBuilder();
    for (long i = a.token;; i++) {
      byte ch = seg.getByte(i);
      if (ch == 0) {
        return sb.toString();
      }
      sb.append((char) ch);
    }
  }

  private static boolean isNullCarrier(Addr a) {
    return a != null && a.owner == null && a.token == 0L;
  }

  public static void main(String[] args) {
    PosixFdOps.selectNativeProfile();
    NativeSegment masterSeg = new NativeSegment(8L);
    NativeSegment slaveSeg = new NativeSegment(8L);
    NativeSegment bufSeg = new NativeSegment(64L);
    NativeSegment tinySeg = new NativeSegment(4L);
    int master = -1;
    int slave = -1;
    try {
      // ---- Positive: real pty via openpty; ptsname(master) names the slave.
      int rc = PosixTermOps.openpty(masterSeg.addr(0L), slaveSeg.addr(0L),
          Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr());
      check(rc == 0, "openpty rc=0, got " + rc);
      master = masterSeg.getInt(0L);
      slave = slaveSeg.getInt(0L);
      check(master >= 0 && slave >= 0, "openpty fds valid");
      Addr pts = PosixTerminalNameOps.ptsname(master);
      check(!isNullCarrier(pts), "ptsname(master) non-NULL");
      String ptsName = stringOf(pts);
      check(ptsName.startsWith("/dev/"), "ptsname is a /dev path: " + ptsName);
      Addr tty = PosixTerminalNameOps.ttyname(slave);
      check(!isNullCarrier(tty), "ttyname(slave) non-NULL");
      check(stringOf(tty).equals(ptsName),
          "ttyname(slave) == ptsname(master): " + stringOf(tty) + " vs " + ptsName);
      // ---- Positive: ctermid(nullPtr) and ctermid(caller buffer) identity.
      Addr cterm = PosixTerminalNameOps.ctermid(Addr.nullAddr());
      check(!isNullCarrier(cterm), "ctermid(NULL) non-NULL");
      check(stringOf(cterm).equals("/dev/tty"), "ctermid(NULL) is /dev/tty: " + stringOf(cterm));
      Addr bufAddr = bufSeg.addr(0L);
      Addr ctermBuf = PosixTerminalNameOps.ctermid(bufAddr);
      check(ctermBuf == bufAddr, "ctermid(buf) returns buf itself");
      check(stringOf(bufAddr).equals("/dev/tty"), "ctermid(buf) wrote /dev/tty");
      // ---- Regression: closed fd answers C NULL with EBADF published.
      check(PosixFdOps.close(master) == 0, "close(master)");
      master = -1;
      DeviceErrno.set(0);
      Addr gone = PosixTerminalNameOps.ttyname(-1);
      check(isNullCarrier(gone), "ttyname(bad fd) is C NULL carrier");
      check(DeviceErrno.get() == DeviceErrno.EBADF,
          "ttyname(bad fd) errno EBADF, got " + DeviceErrno.get());
      Addr gonePts = PosixTerminalNameOps.ptsname(-1);
      check(isNullCarrier(gonePts), "ptsname(-1) is C NULL carrier");
      check(DeviceErrno.get() != 0, "ptsname(-1) publishes errno");
      // ---- Negative: null Java Addr, closed owner, undersized buffer.
      expectRefuse("ctermid(null)", () -> PosixTerminalNameOps.ctermid(null));
      NativeSegment closed = new NativeSegment(64L);
      Addr closedAddr = closed.addr(0L);
      closed.close();
      expectRefuse("ctermid(closed)", () -> PosixTerminalNameOps.ctermid(closedAddr));
      expectRefuse("ctermid(tiny)", () -> PosixTerminalNameOps.ctermid(tinySeg.addr(0L)));
      System.out.println("PosixTerminalName59Check: PASS (regression + positive + negative)");
    } finally {
      if (slave >= 0) {
        PosixFdOps.close(slave);
      }
      if (master >= 0) {
        PosixFdOps.close(master);
      }
      masterSeg.close();
      slaveSeg.close();
      bufSeg.close();
      tinySeg.close();
    }
  }
}
