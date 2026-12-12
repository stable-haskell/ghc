// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused triad for the unix pseudoterminal legs (slot pty57):
 * {@link PosixTermOps#openpty} (five address lanes, three nullable)
 * and the unix {@code tcgetattr}/{@code tcsetattr} termios lanes.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.PosixPty57Check} (integrator-run).
 * <ul>
 * <li>Regression: {@code openpty} required writable OUTPUT spans for
 *   its const-input {@code termios}/{@code winsize} arguments, so a
 *   read-only termios buffer legal in C was REFUSED before the call.
 * <li>Positive: pinned-caller shape {@code openpty(m, s, NULL, NULL,
 *   NULL)} in both NULL spellings (Java null and {@code Addr.nullAddr()})
 *   returns 0 with two distinct fds; a read-only const termios+winsize
 *   pair is accepted; {@code tcgetattr} on the new slave fd succeeds.
 * <li>Negative: null/short required fd out-params and short nullable
 *   spans refuse before any call; null termios to
 *   {@code tcgetattr}/{@code tcsetattr} refuses (required span).
 * </ul>
 */
public final class PosixPty57Check {
  private PosixPty57Check() {}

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

  public static void main(String[] args) {
    PosixTermOps.selectNativeProfile();
    PosixFdOps.selectNativeProfile();
    nullShapeLegs();
    constInputLegs();
    refusalLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-pty57-cases " + passed);
  }

  private static void closePair(NativeSegment master, NativeSegment slave) {
    int m = master.getInt(0);
    int s = slave.getInt(0);
    if (m >= 0) {
      PosixFdOps.close(m);
    }
    if (s >= 0) {
      PosixFdOps.close(s);
    }
  }

  private static void nullShapeLegs() {
    Addr nul = Addr.nullAddr();
    try (NativeSegment master = new NativeSegment(4);
        NativeSegment slave = new NativeSegment(4)) {
      // Pinned caller: nullPtr nullPtr nullPtr, Java-null spelling.
      int rc = PosixTermOps.openpty(master.addr(0), slave.addr(0), null, null, null);
      int m = master.getInt(0);
      int s = slave.getInt(0);
      check("openpty.null-java", rc == 0 && m >= 0 && s >= 0 && m != s,
          "rc=" + rc + " m=" + m + " s=" + s);
      if (rc == 0) {
        try (NativeSegment tios = new NativeSegment(PosixTermOps.termiosSize())) {
          int trc = PosixTermOps.tcgetattr(s, tios.addr(0));
          check("openpty.slave-tcgetattr", trc == 0, "rc=" + trc);
          DeviceErrno.set(DeviceErrno.EIO);
          int src = PosixTermOps.tcsetattr(s, 0L, tios.addr(0));
          check("openpty.slave-tcsetattr", src == 0, "rc=" + src);
        }
      }
      closePair(master, slave);
    }
    try (NativeSegment master = new NativeSegment(4);
        NativeSegment slave = new NativeSegment(4)) {
      // Addr.nullAddr() spelling of the same three NULLs.
      int rc = PosixTermOps.openpty(master.addr(0), slave.addr(0), nul, nul, nul);
      int m = master.getInt(0);
      int s = slave.getInt(0);
      check("openpty.nulladdr", rc == 0 && m >= 0 && s >= 0 && m != s,
          "rc=" + rc + " m=" + m + " s=" + s);
      closePair(master, slave);
    }
  }

  private static void constInputLegs() {
    // Regression: termios/winsize are const inputs to C openpty; a
    // read-only owner must be accepted (was REFUSED as non-writable).
    byte[] tiosBytes = new byte[PosixTermOps.termiosSize()];
    NativeSegment tios = NativeSegment.readOnlyCString(tiosBytes);
    NativeSegment winsize = NativeSegment.readOnlyCString(new byte[8]);
    try (NativeSegment master = new NativeSegment(4);
        NativeSegment slave = new NativeSegment(4)) {
      int rc = PosixTermOps.openpty(
          master.addr(0), slave.addr(0), null, tios.addr(0), winsize.addr(0));
      check("openpty.const-readonly", rc == 0, "rc=" + rc);
      closePair(master, slave);
    }
  }

  private static void refusalLegs() {
    Addr nul = Addr.nullAddr();
    try (NativeSegment master = new NativeSegment(4);
        NativeSegment slave = new NativeSegment(4)) {
      String a = refusedMessage(
          () -> PosixTermOps.openpty(nul, slave.addr(0), null, null, null));
      check("openpty.null-master-refused", a != null, String.valueOf(a));
      String b = refusedMessage(
          () -> PosixTermOps.openpty(master.addr(0), null, null, null, null));
      check("openpty.null-slave-refused", b != null, String.valueOf(b));
      String c = refusedMessage(() -> PosixTermOps.tcgetattr(0L, nul));
      check("tcgetattr.null-termios-refused", c != null, String.valueOf(c));
      String d = refusedMessage(() -> PosixTermOps.tcsetattr(0L, 0L, null));
      check("tcsetattr.null-termios-refused", d != null, String.valueOf(d));
    }
    try (NativeSegment shortBuf = new NativeSegment(2)) {
      String e = refusedMessage(() -> PosixTermOps.openpty(
          shortBuf.addr(0), shortBuf.addr(0), null, null, null));
      check("openpty.short-fd-refused", e != null, String.valueOf(e));
      String f = refusedMessage(() -> PosixTermOps.openpty(
          shortBuf.addr(0), shortBuf.addr(0), null, shortBuf.addr(0), null));
      check("openpty.short-termios-refused", f != null, String.valueOf(f));
    }
  }
}
