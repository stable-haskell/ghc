// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;
import java.util.function.IntSupplier;
/** PidGuard70: pure profile (native access granted, none selected) cannot trigger
 * native waitpid through either twin; selection afterwards binds lazily; a legacy
 * JDK child refuses raw reaps ECHILD on both twins yet still waits via the JDK.
 * Fresh VM required. Run: timeout 120 java --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.PosixPidGuard70Check */
public final class PosixPidGuard70Check {
  private PosixPidGuard70Check() {}
  private static final List<String> FAILURES = new ArrayList<>();
  private static final List<NativeSegment> SEGS = new ArrayList<>();
  private static void check(String n, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + (ok ? "" : ": " + d));
    if (!ok) FAILURES.add(n);
  }
  private static NativeSegment seg() {
    NativeSegment s = new NativeSegment(4L); s.setInt(0L, -999); SEGS.add(s); return s;
  }
  private static long spawnSh(String script) {
    return DirectoryAndProcessOps.spawnProcess(new String[] {"/bin/sh", "-c", script}, null);
  }
  private static void refusePure(String n, IntSupplier op) {
    DeviceErrno.set(12345);
    try {
      op.getAsInt();
      check(n, false, "no refusal");
    } catch (IllegalStateException e) {
      check(n, e.getMessage() != null && e.getMessage().contains("native profile")
          && DeviceErrno.get() == 12345, "msg=" + e.getMessage() + " errno=" + DeviceErrno.get());
    }
  }
  private static int pollStatus(long pid) {
    for (int i = 0; i < 5000; i++) {
      int w = PosixPidOps.waitpidStatus(pid, 1);
      if (w != -2) return w;
      LockSupport.parkNanos(1_000_000L);
    }
    return Integer.MIN_VALUE;
  }
  private static int pollTwin(long pid, Addr st) {
    for (int i = 0; i < 5000; i++) {
      int rc = PosixPidOps.waitpid(pid, st, 1L);
      if (rc != 0) return rc;
      LockSupport.parkNanos(1_000_000L);
    }
    return Integer.MIN_VALUE;
  }
  public static void main(String[] args) throws Exception {
    long own = ProcessHandle.current().pid();
    // Regression: pure phase. Native access is granted by the launch
    // flags, but no profile is selected, so neither twin may bind or
    // downcall waitpid, availability is false, and errno is untouched.
    check("pure.not-selected", !PosixFdOps.isNativeProfile(), "already native");
    check("pure.unavailable", !PosixPidOps.waitpidAvailable(), "bound in pure");
    NativeSegment pureSeg = seg();
    refusePure("pure.status-refused", () -> PosixPidOps.waitpidStatus(own, 1));
    refusePure("pure.waitpid-refused",
        () -> PosixPidOps.waitpid(own, Addr.nativeAddr(pureSeg, 0), 1L));
    check("pure.status-untouched", pureSeg.getInt(0L) == -999, "word=" + pureSeg.getInt(0L));
    // A child spawned now takes the legacy JDK shape (no native spawn path).
    long hLegacy = spawnSh("exit 5");
    long pidLegacy = DirectoryAndProcessOps.pidForHandle(hLegacy);
    check("legacy.spawned", hLegacy > 0 && pidLegacy > 0, "h=" + hLegacy + " pid=" + pidLegacy);
    check("legacy.registered", DirectoryAndProcessOps.handleForPid(pidLegacy) != null
        && DirectoryAndProcessOps.handleForPid(pidLegacy) == hLegacy, "unregistered");
    // Lazy selection after the pure refusals: binds on first native use.
    PosixFdOps.selectNativeProfile();
    check("native.available", PosixPidOps.waitpidAvailable(), "missing after selection");
    // Negative: legacy raw reaps fail closed ECHILD on both twins, no
    // downcall, status cell untouched; the JDK reaper still owns the child.
    DeviceErrno.set(4242);
    int sRc = PosixPidOps.waitpidStatus(pidLegacy, 1);
    check("legacy.status-echild", sRc == -1 && DeviceErrno.get() == DeviceErrno.ECHILD,
        "rc=" + sRc + " errno=" + DeviceErrno.get());
    NativeSegment legSeg = seg(); DeviceErrno.set(4242);
    int wRc = PosixPidOps.waitpid(pidLegacy, Addr.nativeAddr(legSeg, 0), 1L);
    check("legacy.waitpid-echild", wRc == -1 && DeviceErrno.get() == DeviceErrno.ECHILD
        && legSeg.getInt(0L) == -999, "rc=" + wRc + " errno=" + DeviceErrno.get());
    check("legacy.jdk-still-waits", DirectoryAndProcessOps.waitForProcess(hLegacy) == 5,
        "starved by a raw reap");
    // Negative: bad option bits stay EINVAL with no downcall (own pid is no child).
    DeviceErrno.set(4242);
    int bRc = PosixPidOps.waitpidStatus(own, 1 << 20);
    check("neg.options-einval", bRc == -1 && DeviceErrno.get() == DeviceErrno.EINVAL,
        "rc=" + bRc + " errno=" + DeviceErrno.get());
    // Negative: a non-child pid is a kernel ECHILD on the twin, word untouched.
    NativeSegment ownSeg = seg(); DeviceErrno.set(4242);
    int oRc = PosixPidOps.waitpid(own, Addr.nativeAddr(ownSeg, 0), 1L);
    check("neg.nonchild-echild", oRc == -1 && DeviceErrno.get() == DeviceErrno.ECHILD
        && ownSeg.getInt(0L) == -999, "rc=" + oRc + " errno=" + DeviceErrno.get());
    // Positive: with the signal lane selected, posix children reap through
    // both twins, exactly once across them.
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    long h7 = spawnSh("exit 7");
    long pid7 = DirectoryAndProcessOps.pidForHandle(h7);
    check("posix.status-word", pollStatus(pid7) == (7 << 8), "pid=" + pid7);
    NativeSegment dup = seg(); DeviceErrno.set(4242);
    int dRc = PosixPidOps.waitpid(pid7, Addr.nativeAddr(dup, 0), 1L);
    check("posix.exactly-one", dRc == -1 && DeviceErrno.get() == DeviceErrno.ECHILD
        && dup.getInt(0L) == -999, "rc=" + dRc + " errno=" + DeviceErrno.get());
    long h9 = spawnSh("exit 9");
    long pid9 = DirectoryAndProcessOps.pidForHandle(h9);
    NativeSegment st9 = seg();
    int tRc = pollTwin(pid9, Addr.nativeAddr(st9, 0));
    check("posix.twin-word", tRc == (int) pid9 && st9.getInt(0L) == (9 << 8),
        "rc=" + tRc + " word=" + st9.getInt(0L));
    for (NativeSegment s : SEGS) {
      if (!s.isClosed()) s.close();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("PosixPidGuard70Check: FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("PosixPidGuard70Check: ok");
  }
}
