// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Behavioral checks for {@link DirectoryAndProcessOps} (slot process57): the
 * pinned process {@code getProcessExitCode} / {@code terminateProcess}
 * out-pointer protocol over handles minted by
 * {@link DirectoryAndProcessOps#spawnProcess} (the same {@code (long)}
 * registry the legs delegate to). Covers the exited-child write
 * through the out pointer, the still-running {@code 0}, the signaled
 * mapping, and fail-closed unknown / non-positive handles with the
 * {@code EBADF} errno and an untouched out pointer. Requires native access.
 */
public final class PosixChild57Check {
  private PosixChild57Check() {}

  private static int total = 0;
  private static int failed = 0;

  private static void check(String name, boolean cond, String detail) {
    total++;
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failed++;
      System.out.println("FAIL " + name + " :: " + detail);
    }
  }

  private static int pollUntilSettled(long handle, Addr out, long deadlineNanos) {
    int rc = DirectoryAndProcessOps.getProcessExitCode(handle, out);
    while (rc == 0 && System.nanoTime() < deadlineNanos) {
      try {
        Thread.sleep(5L);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        break;
      }
      rc = DirectoryAndProcessOps.getProcessExitCode(handle, out);
    }
    return rc;
  }

  public static void main(String[] args) {
    NativeSegment seg = new NativeSegment(4);
    Addr out = Addr.nativeAddr(seg, 0L);
    out.writeInt32OffAt(0L, 0x11223344L);
    long unknown = 9_000_000_000L;

    // Negative and unknown handles fail closed: -1, EBADF, out untouched.
    DeviceErrno.set(0);
    int rcNeg = DirectoryAndProcessOps.getProcessExitCode(-7L, out);
    check("get-negative", rcNeg == -1 && DeviceErrno.get() == DeviceErrno.EBADF
            && out.readInt32OffAt(0L) == 0x11223344L,
        "rc=" + rcNeg + " errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
    int rcUnknown = DirectoryAndProcessOps.getProcessExitCode(unknown, out);
    check("get-unknown", rcUnknown == -1 && DeviceErrno.get() == DeviceErrno.EBADF
            && out.readInt32OffAt(0L) == 0x11223344L,
        "rc=" + rcUnknown + " errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
    int termUnknown = DirectoryAndProcessOps.terminateProcess(unknown);
    check("terminate-unknown", termUnknown == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + termUnknown + " errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
    int termZero = DirectoryAndProcessOps.terminateProcess(0L);
    check("terminate-zero", termZero == -1 && DeviceErrno.get() == DeviceErrno.EBADF,
        "rc=" + termZero + " errno=" + DeviceErrno.get());

    PosixFdOps.selectNativeProfile();
    // Exited child: poll reports 1 and writes the code through out.
    long exited = DirectoryAndProcessOps.spawnProcess(
        new String[] {"/bin/sh", "-c", "exit 7"}, null);
    check("spawn-exited", exited > 0, "handle=" + exited);
    if (exited > 0) {
      int rc = pollUntilSettled(exited, out, System.nanoTime() + 10_000_000_000L);
      check("get-exited", rc == 1 && out.readInt32OffAt(0L) == 7L,
          "rc=" + rc + " out=" + out.readInt32OffAt(0L));
    }

    // Running child: poll reports 0; terminate delivers; the signal
    // death returns 1 and stores -SIGTERM per process cbits/posix/runProcess.c.
    long sleeper = DirectoryAndProcessOps.spawnProcess(
        new String[] {"/bin/sh", "-c", "exec sleep 30"}, null);
    check("spawn-sleeper", sleeper > 0, "handle=" + sleeper);
    if (sleeper > 0) {
      try {
        out.writeInt32OffAt(0L, 0x11223344L);
        int running = DirectoryAndProcessOps.getProcessExitCode(sleeper, out);
        check("get-running", running == 0 && out.readInt32OffAt(0L) == 0x11223344L,
            "rc=" + running + " out=" + out.readInt32OffAt(0L));
        int term = DirectoryAndProcessOps.terminateProcess(sleeper);
        check("terminate-running", term == 0, "rc=" + term);
        int settled = pollUntilSettled(sleeper, out, System.nanoTime() + 10_000_000_000L);
        check("get-signaled", settled == 1 && out.readInt32OffAt(0L) == -15L,
            "rc=" + settled + " out=" + out.readInt32OffAt(0L));
      } finally {
        DirectoryAndProcessOps.terminateProcess(sleeper);
      }
    }

    // These statuses collide with the legacy failure and running sentinels.
    for (int sig : new int[] {1, 2}) {
      long h = DirectoryAndProcessOps.spawnProcess(
          new String[] {"/bin/sh", "-c", "kill -" + sig + " $$"}, null);
      check("self-signal-spawn-" + sig, h > 0, "handle=" + h);
      if (h > 0) {
        int rc = pollUntilSettled(h, out, System.nanoTime() + 10_000_000_000L);
        check("signal-status-" + sig, rc == 1 && out.readInt32OffAt(0L) == -sig,
            "rc=" + rc + " status=" + out.readInt32OffAt(0L));
      }
    }
    seg.close();
    System.out.println("PosixChild57Check: " + (total - failed) + "/" + total + " ok");
    System.exit(failed == 0 ? 0 : 1);
  }
}
