// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
/**
 * Focused triad for {@link PosixIdentityOps} (slot pid53, Goal 0037).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.PosixIdentityOps53Check}. Exits nonzero on
 * any failure (integrator-run; no builds this wave).
 * <ul>
 * <li>Regression: the eight identity labels had no owning RTS leg;
 *   each now binds through this class and agrees with the independent
 *   pre-existing {@link PosixPidOps} legs / JDK {@code ProcessHandle}.
 * <li>Positive: uid/gid unsigned widening (hermetic + live equality),
 *   {@code getpgrp() == getpgid(0)}, {@code sysconf(_SC_OPEN_MAX)}
 *   agreement, errno preserved on success.
 * <li>Negative: non-LP64 / unknown-OS profiles refuse, {@code
 *   getpgid(-1)} and bogus {@code sysconf} names answer -1 with errno
 *   published and no fabricated success value.
 * </ul>
 */
public final class PosixIdentityOps53Check {
  private PosixIdentityOps53Check() {}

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
    profileRows();
    checkedIdRows();
    nativeRows();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-identity53-cases " + passed);
  }

  private static void profileRows() {
    check("profile.darwin64",
        PosixIdentityOps.profileFor("Mac OS X", "x86_64").equals("darwin64"), "");
    check("profile.linux64",
        PosixIdentityOps.profileFor("Linux", "aarch64").equals("linux64"), "");
    check("profile.darwin-arm64",
        PosixIdentityOps.profileFor("Darwin", "arm64").equals("darwin64"), "");
    String win = refusedMessage(() -> PosixIdentityOps.profileFor("Windows 11", "amd64"));
    check("profile.windows-refused", win != null && win.contains("no pinned LP64"),
        String.valueOf(win));
    String i386 = refusedMessage(() -> PosixIdentityOps.profileFor("Linux", "x86"));
    check("profile.32bit-refused", i386 != null && i386.contains("no pinned LP64"),
        String.valueOf(i386));
    String nul = refusedMessage(() -> PosixIdentityOps.profileFor(null, "amd64"));
    check("profile.null-refused", nul != null && nul.contains("null os/arch"),
        String.valueOf(nul));
  }

  private static void checkedIdRows() {
    check("checkedid.zero", PosixIdentityOps.checkedId(0) == 0L, "");
    check("checkedid.minus1", PosixIdentityOps.checkedId(-1) == 4294967295L, "");
    check("checkedid.min-int",
        PosixIdentityOps.checkedId(Integer.MIN_VALUE) == 2147483648L, "");
    check("checkedid.max-int",
        PosixIdentityOps.checkedId(Integer.MAX_VALUE) == 2147483647L, "");
  }

  private static void nativeRows() {
    String prof;
    try {
      prof = PosixIdentityOps.profile();
    } catch (IllegalStateException e) {
      check("native.profile", e.getMessage() != null
          && e.getMessage().startsWith("REFUSED"), String.valueOf(e.getMessage()));
      return;
    }
    System.out.println("posix-identity53 profile: " + prof);
    try {
      PosixFdOps.requireNativeAccess();
      check("native.access-granted", true, "");
    } catch (IllegalStateException e) {
      check("native.access-granted", false, String.valueOf(e.getMessage()));
      return;
    }
    PosixFdOps.selectNativeProfile();
    check("native.all-bound", PosixIdentityOps.allBound(), "a family symbol is unbound");

    // Regression/positive: agree with the independent PosixPidOps legs.
    check("native.getuid", PosixIdentityOps.getuid() == PosixPidOps.getuid(),
        PosixIdentityOps.getuid() + " vs " + PosixPidOps.getuid());
    check("native.geteuid", PosixIdentityOps.geteuid() == PosixPidOps.geteuid(), "");
    check("native.getgid", PosixIdentityOps.getgid() == PosixPidOps.getgid(), "");
    check("native.getegid", PosixIdentityOps.getegid() == PosixPidOps.getegid(), "");
    check("native.ids-in-word32",
        PosixIdentityOps.getuid() >= 0L && PosixIdentityOps.getuid() <= 4294967295L
            && PosixIdentityOps.getegid() >= 0L, "");
    check("native.getppid", PosixIdentityOps.getppid() == PosixPidOps.getppid(),
        PosixIdentityOps.getppid() + " vs " + PosixPidOps.getppid());
    int selfPgidPidOps = (int) PosixPidOps.getpgid(0L);
    check("native.getpgrp-eq-getpgid0",
        PosixIdentityOps.getpgrp() == PosixIdentityOps.getpgid(0)
            && PosixIdentityOps.getpgrp() == selfPgidPidOps
            && PosixIdentityOps.getpgrp() > 0, "");
    int openMax = PosixLibcLookup.scOpenMaxFor(System.getProperty("os.name", ""));
    check("native.sysconf-open-max", openMax >= 0
        && PosixIdentityOps.sysconf(openMax) == PosixPidOps.sysconfOpenMax()
        && PosixIdentityOps.sysconf(openMax) > 0L, "");

    // Positive: success preserves the errno cell.
    DeviceErrno.set(DeviceErrno.EBADF);
    PosixIdentityOps.getuid();
    PosixIdentityOps.getpgid(0);
    PosixIdentityOps.sysconf(openMax);
    check("native.success-errno-preserved", DeviceErrno.get() == DeviceErrno.EBADF,
        "errno=" + DeviceErrno.get());

    // Negative: kernel-judged failures answer -1 with errno published.
    DeviceErrno.set(DeviceErrno.EBADF);
    int badPgid = PosixIdentityOps.getpgid(-1);
    check("negative.getpgid-neg1", badPgid == -1
        && DeviceErrno.get() == DeviceErrno.ESRCH,
        "rc=" + badPgid + " errno=" + DeviceErrno.get());
    DeviceErrno.set(DeviceErrno.EBADF);
    long badSysconf = PosixIdentityOps.sysconf(Integer.MAX_VALUE);
    check("negative.sysconf-bogus-name", badSysconf == -1L
        && DeviceErrno.get() == DeviceErrno.EINVAL,
        "rc=" + badSysconf + " errno=" + DeviceErrno.get());
  }
}
