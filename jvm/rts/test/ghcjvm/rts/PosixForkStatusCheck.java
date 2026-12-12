// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused triad for the target-defined unavailable {@code fork()}
 * leg of {@link PosixPidOps} (slot forkffi35, Goal 0037):
 *
 * <ul>
 *   <li>regression: {@code PosixPidOps.fork()} exists and answers
 *       {@code -1} (the pinned {@code c_fork} shape was refused in
 *       production lowering, probe28 FAIL 115);</li>
 *   <li>positive: every call publishes the real host-ABI
 *       {@code ENOSYS} (Darwin 78, Linux 38) to the {@link
 *       DeviceErrno} cell read back by {@code __hscore_get_errno},
 *       repeatably, overwriting any stale errno;</li>
 *   <li>negative: no call ever returns a pid-shaped value
 *       ({@code 0} child or positive parent), and the platform
 *       seam refuses a null probe string.</li>
 * </ul>
 *
 * <p>No fork is ever issued: this check and the leg it pins are
 * pure JVM state (one {@link DeviceErrno} write), so running it
 * cannot replicate the process. The Haskell thread primitive
 * {@code fork#} ({@link ForkOps}) is a different operation and
 * is not exercised here.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.PosixForkStatusCheck}
 */
public final class PosixForkStatusCheck {
  private PosixForkStatusCheck() {}

  private static int expectedEnosys() {
    String os = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT);
    return (os.contains("mac") || os.contains("darwin")) ? 78 : 38;
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      throw new AssertionError(name + (detail == null ? "" : ": " + detail));
    }
  }

  public static void main(String[] args) {
    int enosys = expectedEnosys();
    // Platform seam (+): Darwin 78, Linux 38, host constant agrees.
    check("enosys-darwin", PosixPidOps.enosysFor("Mac OS X") == 78
        && PosixPidOps.enosysFor("Darwin") == 78, "want 78");
    check("enosys-linux", PosixPidOps.enosysFor("Linux") == 38, "want 38");
    check("enosys-host", PosixPidOps.ENOSYS == enosys,
        "want " + enosys + " saw " + PosixPidOps.ENOSYS);
    // Regression (+): -1 with the device errno cell set to ENOSYS.
    DeviceErrno.set(0);
    int rc = PosixPidOps.fork();
    check("fork-minus1", rc == -1, "want -1 saw " + rc);
    check("fork-errno", DeviceErrno.get() == enosys,
        "want " + enosys + " saw " + DeviceErrno.get());
    // Positive: repeatable, and overwrites a stale errno cell.
    DeviceErrno.set(5);
    int rc2 = PosixPidOps.fork();
    check("fork-repeat", rc2 == -1 && DeviceErrno.get() == enosys,
        "want -1/" + enosys + " saw " + rc2 + "/" + DeviceErrno.get());
    // Negative: never a fake pid (0 or positive would be pid-shaped).
    check("fork-not-pid", rc != 0 && rc < 0 && rc2 != 0 && rc2 < 0,
        "rc=" + rc + " rc2=" + rc2);
    // Negative: null platform probe refuses fail-closed.
    boolean refused = false;
    try {
      PosixPidOps.enosysFor(null);
    } catch (IllegalArgumentException e) {
      refused = "osName must be non-null".equals(e.getMessage());
    }
    check("enosys-null-refused", refused, "want IllegalArgumentException");
    System.out.println("PosixForkStatusCheck: ok");
  }
}
