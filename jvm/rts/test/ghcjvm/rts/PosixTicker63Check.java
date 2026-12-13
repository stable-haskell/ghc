// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Temp-only PosixTickerOps triad (timer63): regression the pinned
 * rtsTimerSignal/stopTimer shapes answer at all; positive the pinned
 * SIGALRM constant and saturating timer_disabled counter with errno
 * preserved; negative unknown profiles and out-of-table signi refuse
 * loudly with no state change. No host timer is ever touched. */
public final class PosixTicker63Check {
  private PosixTicker63Check() {}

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
    runTriad();
    System.out.println("PosixTicker63Check: PASS (regression + positive + negative)");
  }

  private static void runTriad() {
    // ---- Positive: pinned SIGALRM (Pthread/TimerFd ticker) value.
    DeviceErrno.set(4242);
    int sig = PosixTickerOps.rtsTimerSignal();
    check(sig == 14, "rtsTimerSignal is SIGALRM 14, got " + sig);
    check(sig >= 1 && sig < SignalHandlerStore.nsig(),
        "rtsTimerSignal inside the RTS signal table");
    check(DeviceErrno.get() == 4242, "rtsTimerSignal preserves errno");
    check(PosixTickerOps.rtsTimerSignal() == sig, "rtsTimerSignal is idempotent");
    check(PosixTickerOps.layoutFor("Mac OS X", "aarch64").sigalrm == 14,
        "Darwin64 SIGALRM pin");
    check(PosixTickerOps.layoutFor("Linux", "x86_64").sigalrm == 14,
        "Linux64 SIGALRM pin");

    // ---- Positive: saturating counter, exactly +1 per stopTimer.
    long before = PosixTickerOps.timerDisabledCountForTest();
    DeviceErrno.set(4242);
    PosixTickerOps.stopTimer();
    check(PosixTickerOps.timerDisabledCountForTest() == before + 1,
        "stopTimer increments timer_disabled by exactly 1");
    check(DeviceErrno.get() == 4242, "stopTimer preserves errno");
    PosixTickerOps.stopTimer();
    PosixTickerOps.stopTimer();
    check(PosixTickerOps.timerDisabledCountForTest() == before + 3,
        "repeated stopTimer accumulates (upstream counter pairing)");
    check(PosixTickerOps.incrementSaturating(0L) == 1L, "saturating inc from 0");
    check(PosixTickerOps.incrementSaturating(Long.MAX_VALUE - 1L) == Long.MAX_VALUE,
        "saturating inc reaches MAX");
    check(PosixTickerOps.incrementSaturating(Long.MAX_VALUE) == Long.MAX_VALUE,
        "saturating inc never wraps to running");

    // ---- Negative: unpinned profiles refuse before any readout.
    expectRefuse("unknown OS layout", () -> PosixTickerOps.layoutFor("Plan9", "aarch64"));
    expectRefuse("unknown arch layout", () -> PosixTickerOps.layoutFor("Linux", "riscv64"));
    expectRefuse("null OS layout", () -> PosixTickerOps.layoutFor(null, "aarch64"));
    expectRefuse("null arch layout", () -> PosixTickerOps.layoutFor("Linux", null));

    // ---- Negative: signo outside the RTS table refuses; no readout.
    expectRefuse("sigalrm above table bound",
        () -> PosixTickerOps.rtsTimerSignalForLayout(new PosixTickerOps.Layout("bogus", 99)));
    expectRefuse("sigalrm at table bound",
        () -> PosixTickerOps.rtsTimerSignalForLayout(
            new PosixTickerOps.Layout("bogus", SignalHandlerStore.nsig())));
    expectRefuse("sigalrm zero",
        () -> PosixTickerOps.rtsTimerSignalForLayout(new PosixTickerOps.Layout("bogus", 0)));
    expectRefuse("sigalrm negative",
        () -> PosixTickerOps.rtsTimerSignalForLayout(new PosixTickerOps.Layout("bogus", -1)));
    check(DeviceErrno.get() == 4242, "refusals preserve errno");
    check(PosixTickerOps.timerDisabledCountForTest() == before + 3,
        "refusals do not mutate timer_disabled");
  }
}
