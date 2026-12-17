// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W307 triad for {@link PosixTermOps} scalar/span discipline.
 *
 * <ul>
 * <li>Regression: {@code fstat}/{@code tcgetattr}/{@code tcsetattr}/
 *   {@code sigaddset}/{@code sigprocmask} bare-cast the long lane to
 *   CInt, so fd {@code 2^32} truncated to fd 0 and succeeded; and
 *   {@code openpty}'s {@code name} was trimmed to its first NUL and
 *   handed to libc as an input C string, although libc writes the
 *   slave name unbounded into that buffer (past a short segment end).
 * <li>Positive: out-of-int32 scalars refuse before any downcall with
 *   errno untouched; a tiny/read-only/offset name buffer refuses
 *   before any downcall (no fds allocated); a 1024-byte writable name
 *   buffer receives the slave name; {@code fstat}/{@code tcgetattr}
 *   on the slave fd succeed; success preserves the errno cell.
 * <li>Negative: {@code fstat(-1)} is the kernel's {@code -1}/EBADF.
 * </ul>
 */
public final class PosixEnvFsW307Check {
  private PosixEnvFsW307Check() {}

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

  private static String refused(Runnable r) {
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

  public static void main(String[] args) {
    PosixTermOps.selectNativeProfile();
    PosixFdOps.selectNativeProfile();
    truncationLegs();
    openptyNameLegs();
    errnoLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-envfs-w307-cases " + passed);
  }

  private static void truncationLegs() {
    try (NativeSegment stat = new NativeSegment(144);
        NativeSegment tios = new NativeSegment(PosixTermOps.termiosSize());
        NativeSegment set = new NativeSegment(128)) {
      DeviceErrno.set(42);
      String a = refused(() -> PosixTermOps.fstat(4294967296L, stat.addr(0)));
      check("reg-fstat-fd-truncation", a != null && DeviceErrno.get() == 42, String.valueOf(a));
      String b = refused(() -> PosixTermOps.tcgetattr(4294967296L, tios.addr(0)));
      check("reg-tcgetattr-fd-truncation", b != null && DeviceErrno.get() == 42, String.valueOf(b));
      String c = refused(() -> PosixTermOps.tcsetattr(0L, 4294967296L, tios.addr(0)));
      check("neg-tcsetattr-action-truncation", c != null, String.valueOf(c));
      String d = refused(() -> PosixTermOps.sigaddset(set.addr(0), 4294967296L + 9L));
      check("neg-sigaddset-signo-truncation", d != null, String.valueOf(d));
      String e = refused(() -> PosixTermOps.sigprocmask(4294967296L, null, null));
      check("neg-sigprocmask-how-truncation", e != null, String.valueOf(e));
      String f = refused(() -> PosixTermOps.fstat(-4294967297L, stat.addr(0)));
      check("neg-fstat-negative-truncation", f != null, String.valueOf(f));
    }
  }

  private static void openptyNameLegs() {
    try (NativeSegment master = new NativeSegment(4);
        NativeSegment slave = new NativeSegment(4);
        NativeSegment tiny = new NativeSegment(4)) {
      master.setInt(0, -777);
      slave.setInt(0, -777);
      tiny.setByte(0, (byte) 0);
      DeviceErrno.set(42);
      String a = refused(() -> PosixTermOps.openpty(
          master.addr(0), slave.addr(0), tiny.addr(0), null, null));
      check("reg-openpty-tiny-name", a != null && DeviceErrno.get() == 42
          && master.getInt(0) == -777 && slave.getInt(0) == -777, String.valueOf(a));
    }
    NativeSegment roName = NativeSegment.readOnlyCString(new byte[1024]);
    try (NativeSegment master = new NativeSegment(4);
        NativeSegment slave = new NativeSegment(4)) {
      String b = refused(() -> PosixTermOps.openpty(
          master.addr(0), slave.addr(0), roName.addr(0), null, null));
      check("neg-openpty-readonly-name", b != null, String.valueOf(b));
    }
    // roName is borrowed pinned storage; intentionally not closed.
    try (NativeSegment master = new NativeSegment(4);
        NativeSegment slave = new NativeSegment(4);
        NativeSegment name = new NativeSegment(1024)) {
      String c = refused(() -> PosixTermOps.openpty(
          master.addr(0), slave.addr(0), name.addr(512L), null, null));
      check("neg-openpty-offset-name", c != null, String.valueOf(c));
      int rc = PosixTermOps.openpty(master.addr(0), slave.addr(0), name.addr(0), null, null);
      int m = master.getInt(0);
      int s = slave.getInt(0);
      StringBuilder sb = new StringBuilder();
      boolean nul = false;
      for (int i = 0; i < 1024; i++) {
        byte ch = name.getByte(i);
        if (ch == 0) {
          nul = true;
          break;
        }
        sb.append((char) ch);
      }
      check("pos-openpty-name", rc == 0 && m >= 0 && s >= 0 && m != s && nul
          && sb.toString().startsWith("/dev/"), "rc=" + rc + " name=" + sb);
      if (rc == 0) {
        try (NativeSegment stat = new NativeSegment(144);
            NativeSegment tios = new NativeSegment(PosixTermOps.termiosSize())) {
          int frc = PosixTermOps.fstat(s, stat.addr(0));
          check("pos-fstat-slave", frc == 0 && PosixOpenFlags.s_ischr(PosixTermOps.statMode(stat.addr(0))),
              "rc=" + frc);
          int trc = PosixTermOps.tcgetattr(s, tios.addr(0));
          check("pos-tcgetattr-slave", trc == 0, "rc=" + trc);
        }
      }
      closePair(master, slave);
    }
  }

  private static void errnoLegs() {
    try (NativeSegment set = new NativeSegment(128);
        NativeSegment stat = new NativeSegment(144)) {
      DeviceErrno.set(42);
      int rc = PosixTermOps.sigemptyset(set.addr(0));
      check("pos-errno-preserved", rc == 0 && DeviceErrno.get() == 42,
          "rc=" + rc + " errno=" + DeviceErrno.get());
      int brc = PosixTermOps.fstat(-1L, stat.addr(0));
      check("neg-fstat-badfd-ebadf", brc == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
          "rc=" + brc + " errno=" + DeviceErrno.get());
    }
  }
}
