// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W312 triad for {@link SignalInstallOps} signo bounds/non-catchable
 * refusal, {@link Delay} negative/overflow microseconds, {@link
 * WaitStatusOps}/{@link ProcessWaitOps} status handling, and {@link
 * SemaphoreWaitOps} lane cancel semantics. Pure profile only (no native
 * binding is selected): valid installs refuse in the delegate, invalid
 * shapes refuse at the facade, process-wait refusals publish errno.
 */
public final class SignalDelayWaitW312Check {
  private SignalDelayWaitW312Check() {}

  private static int failures;

  private static void ck(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) failures++;
  }

  private static String refused(Runnable r) {
    try {
      r.run();
      return "<no-throw>";
    } catch (IllegalStateException e) {
      return String.valueOf(e.getMessage());
    } catch (Throwable t) {
      return "<wrong:" + t + ">";
    }
  }

  private static void signalInstall() {
    Addr mask = Addr.nullAddr();
    int maxSig = SignalTerminal.maxSignal();
    // Regression: signi that used to cross int32 narrowing into the delegate.
    for (long bad : new long[] {0L, -1L, -9L, (long) maxSig + 1L, Integer.MAX_VALUE}) {
      String m = refused(() -> SignalInstallOps.installNullMask(bad, -5L, mask));
      ck("reg-sig-bound-" + bad, m.startsWith("REFUSED") && m.contains("SignalInstallOps")
          && m.contains("sig") && !m.contains("native profile"), m);
    }
    // Negative: non-catchable SIGKILL/SIGSTOP refuse for any SPI at the facade.
    int stop = maxSig == 31 ? 17 : 19;
    for (long nc : new long[] {9L, stop}) {
      String m = refused(() -> SignalInstallOps.installNullMask(nc, -4L, mask));
      ck("neg-noncatchable-" + nc, m.startsWith("REFUSED") && m.contains("non-catchable")
          && m.contains("sig"), m);
      String m2 = refused(() -> SignalInstallOps.installNullMask(nc, -1L, mask));
      ck("neg-noncatchable-dfl-" + nc, m2.contains("non-catchable"), m2);
    }
    // Positive: valid signi (incl. the max boundary) pass the facade and
    // refuse only in the pure-profile delegate.
    for (long good : new long[] {1L, 2L, maxSig}) {
      String m = refused(() -> SignalInstallOps.installNullMask(good, -5L, mask));
      ck("pos-valid-sig-" + good, m.contains("native profile"), m);
    }
    String spi = refused(() -> SignalInstallOps.installNullMask(2L, (long) Integer.MAX_VALUE + 1L, mask));
    ck("neg-spi-range", spi.contains("spi") && spi.contains("SignalInstallOps"), spi);
    String msk = refused(() -> SignalInstallOps.installNullMask(2L, -5L, Addr.pure(1L)));
    ck("neg-mask-shape", msk.contains("mask"), msk);
  }

  private static void delayLeg(String name, long us, long wantKind) {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, us);
      boolean handle = f.blockedOn instanceof TimerService.Handle;
      long dlNanos = handle ? ((TimerService.Handle) f.blockedOn).deadlineNanos : -1L;
      boolean ok;
      if (wantKind == 0) { // already due: negative / zero us never parks in the future
        ok = st == Abi.BLOCK && dlNanos <= System.nanoTime();
      } else if (wantKind == 1) { // finite positive: ~1.5ms ahead, never wrapped
        long ahead = dlNanos - System.nanoTime();
        ok = st == Abi.BLOCK && ahead >= 1_000_000L && ahead <= 5_000_000L;
      } else { // overflow: saturates to Long.MAX_VALUE, never an immediate fire
        ok = st == Abi.BLOCK && dlNanos == Long.MAX_VALUE;
      }
      ck(name, ok, "st=" + st + " dlNanos=" + dlNanos + " handle=" + handle);
    } finally {
      s.shutdown();
    }
  }

  private static void delay() {
    delayLeg("reg-delay-neg1-due", -1L, 0);
    delayLeg("neg-delay-minvalue-due", Long.MIN_VALUE, 0);
    delayLeg("pos-delay-1500us", 1500L, 1);
    delayLeg("reg-delay-overflow-saturates", Long.MAX_VALUE / 1000L + 1L, 2);
    delayLeg("neg-delay-maxus-saturates", Long.MAX_VALUE, 2);
  }

  private static void waitStatus() {
    for (boolean d : new boolean[] {true, false}) {
      String p = d ? "darwin" : "linux";
      ck("pos-" + p + "-exited3", WaitStatusOps.wifExitedOn(d, 0x300) == 1
          && WaitStatusOps.wExitStatusOn(d, 0x300) == 3
          && WaitStatusOps.wifSignaledOn(d, 0x300) == 0
          && WaitStatusOps.wTermSigOn(d, 0x300) == 0, "0x300");
      ck("pos-" + p + "-signaled9-core", WaitStatusOps.wifSignaledOn(d, 0x089) == 1
          && WaitStatusOps.wTermSigOn(d, 0x089) == 9
          && WaitStatusOps.wCoreDumpOn(d, 0x089) == 128
          && WaitStatusOps.wifExitedOn(d, 0x089) == 0, "0x089");
      ck("pos-" + p + "-termsig-boundary", WaitStatusOps.wifSignaledOn(d, 0x7e) == 1
          && WaitStatusOps.wTermSigOn(d, 0x7e) == 0x7e
          && WaitStatusOps.wifSignaledOn(d, 0x7f) == 0
          && WaitStatusOps.wifExitedOn(d, 0x7f) == 0, "0x7e/0x7f");
    }
    ck("pos-stopped20", WaitStatusOps.wifStoppedOn(true, 0x147f) == 1
        && WaitStatusOps.wifStoppedOn(false, 0x147f) == 1
        && WaitStatusOps.wStopSigOn(true, 0x147f) == 20
        && WaitStatusOps.wStopSigOn(false, 0x147f) == 20, "0x147f");
    ck("pos-continued-diverges", WaitStatusOps.wifStoppedOn(true, 0x137f) == 0
        && WaitStatusOps.wifStoppedOn(false, 0x137f) == 1
        && WaitStatusOps.wifStoppedOn(false, 0xffff) == 0
        && WaitStatusOps.wifStoppedOn(true, 0xffff) == 1, "continued");
    boolean nullRefused = false;
    try { WaitStatusOps.darwinFor(null); } catch (IllegalArgumentException e) { nullRefused = true; }
    ck("neg-waitstatus-null-os", nullRefused, "want IAE");
    String unknown = refused(() -> WaitStatusOps.darwinFor("Windows 11"));
    ck("neg-waitstatus-unknown-os", unknown.contains("REFUSED"), unknown);
  }

  private static void processWait() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    DeviceErrno.set(0);
    int st = ProcessWaitOps.waitpid(f, 0L, Addr.nullAddr(), 0L);
    ck("neg-waitpid-pid0", st == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL, "st=" + st + " w0=" + f.w[0]);
    st = ProcessWaitOps.waitpid(f, -7L, Addr.nullAddr(), 0L);
    ck("neg-waitpid-negpid", st == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL, "st=" + st);
    st = ProcessWaitOps.waitpid(f, 5L, Addr.nullAddr(), 0x8000L);
    ck("neg-waitpid-badoptbit", st == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL, "st=" + st);
    // Regression: out-of-int32 options must fail closed, never narrow to WNOHANG.
    st = ProcessWaitOps.waitpid(f, 5L, Addr.nullAddr(), 0x1_0000_0001L);
    ck("reg-waitpid-opt-overflow", st == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL, "st=" + st + " w0=" + f.w[0]);
    st = ProcessWaitOps.waitpid(f, (long) Integer.MAX_VALUE + 1L, Addr.nullAddr(), 0L);
    ck("neg-waitpid-pid-overflow", st == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EINVAL, "st=" + st);
    st = ProcessWaitOps.waitForProcess(f, 0L, Addr.nullAddr());
    ck("neg-waitforprocess-handle0", st == Abi.CONTINUE && f.w[0] == -1
        && DeviceErrno.get() == DeviceErrno.EBADF, "st=" + st + " w0=" + f.w[0]);
  }

  private static SemaphoreWaitOps.Waiter linkWaiter(SemaphoreWaitOps.SemaphoreLane lane, Fiber f) {
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.SEMAPHORE_WAIT,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f, 0L);
    SemaphoreWaitOps.Waiter w = new SemaphoreWaitOps.Waiter(f, edge, lane, null, null, null);
    lane.linking = w;
    lane.link(f, edge);
    lane.linking = null;
    return w;
  }

  private static void semaphore() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    SemaphoreWaitOps.SemaphoreLane intr = new SemaphoreWaitOps.SemaphoreLane(true);
    SemaphoreWaitOps.Waiter w = linkWaiter(intr, f);
    ck("pos-sem-interruptible-kind",
        intr.interruptibility() == Interruptibility.INTERRUPTIBLE, "kind");
    CancelResult r = intr.cancel(f, w.edge);
    ck("reg-sem-interruptible-cancel-removed", r == CancelResult.REMOVED
        && w.dropped && intr.waiters.isEmpty(), "r=" + r);
    SemaphoreWaitOps.SemaphoreLane safe = new SemaphoreWaitOps.SemaphoreLane(false);
    SemaphoreWaitOps.Waiter w2 = linkWaiter(safe, f);
    ck("pos-sem-safe-kind", safe.interruptibility() == Interruptibility.UNINTERRUPTIBLE, "kind");
    CancelResult r2 = safe.cancel(f, w2.edge);
    ck("neg-sem-safe-cancel-refused", r2 == CancelResult.NOT_INTERRUPTIBLE
        && !w2.dropped && safe.waiters.size() == 1, "r=" + r2);
    w2.settled = true;
    ck("neg-sem-settled-cancel-lost", safe.cancel(f, w2.edge) == CancelResult.LOST, "settled");
    safe.afterWake(f, w2.edge);
    ck("pos-sem-afterwake-unlinks", safe.waiters.isEmpty(), "waiters=" + safe.waiters.size());
    ck("neg-sem-foreign-cancel-lost", intr.cancel(f, w.edge) == CancelResult.LOST, "foreign");
  }

  public static void main(String[] args) {
    signalInstall();
    delay();
    waitStatus();
    processWait();
    semaphore();
    System.out.println("failures=" + failures);
    if (failures != 0) System.exit(1);
    System.out.println("SignalDelayWaitW312Check PASS");
  }
}
