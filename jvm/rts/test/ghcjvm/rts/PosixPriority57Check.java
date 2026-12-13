// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
/**
 * Focused triad for {@link PosixPriorityOps} (slot prio57, Goal 0037).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.PosixPriority57Check}. Exits nonzero on
 * any failure (integrator-run; no builds this wave).
 *
 * <p>Safety: this check never changes the host process priority.
 * {@code setpriority} is exercised only with an invalid {@code which}
 * (999), which the kernel rejects with EINVAL before touching any
 * target; {@code nice} is never called live at all (every incr value
 * is kernel-valid and clamps to a real change), so its leg is covered
 * only by the binding probe and the hermetic errno-discipline rows.
 * <ul>
 * <li>Regression: {@code getpriority}/{@code setpriority}/{@code nice}
 *   had no owning RTS leg and refused as unsupported foreign ops.
 * <li>Positive: {@code getpriority(PRIO_PROCESS, 0)} lands in
 *   -20..19 with the errno cell preserved on success; all three
 *   symbols bind through {@link PosixLibcLookup}.
 * <li>Negative: invalid {@code which} answers -1 with EINVAL
 *   published for both getter and setter; a captured-zero -1 is a
 *   legitimate priority, not an error; non-LP64/unknown profiles
 *   refuse.
 * </ul>
 */
public final class PosixPriority57Check {
  private PosixPriority57Check() {}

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
    PosixFdOps.selectNativeProfile();
    profileRows();
    errorDisciplineRows();
    nativeRows();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("posix-priority57-cases " + passed);
  }

  private static void profileRows() {
    check("profile.darwin64",
        PosixPriorityOps.profileFor("Mac OS X", "x86_64").equals("darwin64"), "");
    check("profile.linux64",
        PosixPriorityOps.profileFor("Linux", "aarch64").equals("linux64"), "");
    check("profile.darwin-arm64",
        PosixPriorityOps.profileFor("Darwin", "arm64").equals("darwin64"), "");
    String win = refusedMessage(() -> PosixPriorityOps.profileFor("Windows 11", "amd64"));
    check("profile.windows-refused", win != null && win.contains("no pinned LP64"),
        String.valueOf(win));
    String i386 = refusedMessage(() -> PosixPriorityOps.profileFor("Linux", "x86"));
    check("profile.32bit-refused", i386 != null && i386.contains("no pinned LP64"),
        String.valueOf(i386));
    String nul = refusedMessage(() -> PosixPriorityOps.profileFor(null, "amd64"));
    check("profile.null-refused", nul != null && nul.contains("null os/arch"),
        String.valueOf(nul));
  }

  private static void errorDisciplineRows() {
    check("errdisc.minus1-captured-nonzero-is-error",
        PosixPriorityOps.isErrorResult(-1, DeviceErrno.EINVAL), "");
    check("errdisc.minus1-captured-zero-is-legit-priority",
        !PosixPriorityOps.isErrorResult(-1, 0), "");
    check("errdisc.min20-not-error",
        !PosixPriorityOps.isErrorResult(-20, DeviceErrno.EINVAL), "");
    check("errdisc.zero-not-error-even-with-stale-capture",
        !PosixPriorityOps.isErrorResult(0, DeviceErrno.EINVAL), "");
    check("errdisc.positive-not-error",
        !PosixPriorityOps.isErrorResult(19, 0), "");
  }

  private static void nativeRows() {
    String prof;
    try {
      prof = PosixPriorityOps.profile();
    } catch (IllegalStateException e) {
      check("native.profile", e.getMessage() != null
          && e.getMessage().startsWith("REFUSED"), String.valueOf(e.getMessage()));
      return;
    }
    System.out.println("posix-priority57 profile: " + prof);
    try {
      PosixFdOps.requireNativeAccess();
      check("native.access-granted", true, "");
    } catch (IllegalStateException e) {
      check("native.access-granted", false, String.valueOf(e.getMessage()));
      return;
    }
    check("native.all-bound", PosixPriorityOps.allBound(), "a family symbol is unbound");

    // Positive (non-mutating): own priority reads back in -20..19 and
    // a successful read preserves the errno cell.
    DeviceErrno.set(DeviceErrno.EBADF);
    int prio = PosixPriorityOps.getpriority(0, 0);
    check("native.getpriority-self-in-range", prio >= -20 && prio <= 19,
        "prio=" + prio);
    check("native.getpriority-success-errno-preserved",
        DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());

    // Negative: invalid `which` (999) is rejected by both kernels
    // with EINVAL before any target is touched. In particular the
    // setpriority leg must not mutate the host here.
    DeviceErrno.set(DeviceErrno.EBADF);
    int badGet = PosixPriorityOps.getpriority(999, 0);
    check("negative.getpriority-bad-which", badGet == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL,
        "rc=" + badGet + " errno=" + DeviceErrno.get());
    DeviceErrno.set(DeviceErrno.EBADF);
    int badSet = PosixPriorityOps.setpriority(999, 0, 0);
    check("negative.setpriority-bad-which-no-mutation", badSet == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL,
        "rc=" + badSet + " errno=" + DeviceErrno.get());

    // The host priority is unchanged after the negative setter rows.
    check("native.priority-unchanged-after-negatives",
        PosixPriorityOps.getpriority(0, 0) == prio, "before=" + prio);
  }
}
