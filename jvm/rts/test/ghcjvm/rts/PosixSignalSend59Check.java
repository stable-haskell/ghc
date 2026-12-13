// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
/** Signal-send triad (signal59): regression killpg/raise rows were unsupported;
 * positive signal-0 existence probes of this own disposable process only (sig 0
 * delivers nothing); negative out-of-int32 lanes refuse REFUSED before any
 * downcall and kernel-judged invalid probes answer -1 with errno, never a
 * delivered signal. No live signal is ever sent by this check. */
public final class PosixSignalSend59Check {
  private PosixSignalSend59Check() {}
  private static void check(boolean ok, String msg) {
    if (!ok) throw new AssertionError("FAIL: " + msg);
  }
  private static void expectRefuse(String msg, Runnable body) {
    try {
      body.run();
    } catch (IllegalStateException e) {
      check(e.getMessage() != null && e.getMessage().contains("REFUSED"),
          msg + ": REFUSED expected");
      return;
    }
    throw new AssertionError("FAIL: " + msg + ": expected refusal, call succeeded");
  }
  public static void main(String[] args) {
    PosixFdOps.selectNativeProfile();
    PosixTermOps.selectNativeProfile();
    SignalTerminal.selectNativeProfile();
    int ownPid = PosixPidOps.getpid();
    check(ownPid > 0, "own pid positive");
    // Positive: signal 0 existence probes against this process only.
    DeviceErrno.set(4242);
    check(PosixPidOps.kill(ownPid, 0L) == 0, "kill(ownPid, 0) probes alive");
    check(DeviceErrno.get() == 4242, "successful kill preserves errno");
    check(PosixSignalSendOps.killpg(0L, 0L) == 0, "killpg(own group, 0) probes alive");
    check(DeviceErrno.get() == 4242, "successful killpg preserves errno");
    // Direct native probes on Darwin and Linux both return 0 for raise(0).
    // Negative and oversized signal numbers instead fail with EINVAL.
    DeviceErrno.set(4242);
    check(PosixSignalSendOps.raise(0L) == 0, "raise(0) probes the current thread");
    check(DeviceErrno.get() == 4242, "raise(0) preserves errno");
    check(PosixPidOps.kill(ownPid, -1L) == -1, "kill(ownPid, -1) invalid signo");
    check(DeviceErrno.get() == DeviceErrno.EINVAL, "kill bad signo errno EINVAL");
    check(PosixSignalSendOps.raise(-1L) == -1, "raise(-1) invalid signo");
    check(DeviceErrno.get() == DeviceErrno.EINVAL, "raise(-1) errno EINVAL");
    check(PosixSignalSendOps.raise(1_000_000L) == -1, "raise(huge signo) invalid");
    check(DeviceErrno.get() == DeviceErrno.EINVAL, "raise(huge) errno EINVAL");
    // Negative: nonexistent pid/pgid signal-0 probes answer -1/ESRCH.
    check(PosixPidOps.kill(Integer.MAX_VALUE, 0L) == -1, "kill(absent pid, 0) fails");
    check(DeviceErrno.get() == DeviceErrno.ESRCH, "kill absent pid errno ESRCH");
    check(PosixSignalSendOps.killpg(Integer.MAX_VALUE, 0L) == -1, "killpg(absent pgid, 0) fails");
    check(DeviceErrno.get() == DeviceErrno.ESRCH, "killpg absent pgid errno ESRCH");
    // Negative: out-of-int32 lanes refuse REFUSED before narrowing/downcall.
    DeviceErrno.set(4242);
    expectRefuse("kill pid overflow", () -> PosixPidOps.kill(1L << 40, 0L));
    expectRefuse("kill sig overflow", () -> PosixPidOps.kill(ownPid, 1L << 40));
    expectRefuse("killpg pgid overflow", () -> PosixSignalSendOps.killpg(1L << 40, 0L));
    expectRefuse("killpg sig underflow", () -> PosixSignalSendOps.killpg(0L, -(1L << 40)));
    expectRefuse("raise sig overflow", () -> PosixSignalSendOps.raise(1L << 40));
    expectRefuse("raise sig underflow", () -> PosixSignalSendOps.raise(-(1L << 40)));
    check(DeviceErrno.get() == 4242, "refusals touch neither kernel nor errno cell");
    System.out.println("PosixSignalSend59Check: PASS (regression + positive + negative)");
  }
}
