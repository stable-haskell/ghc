// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.foreign.ValueLayout;
import java.util.concurrent.locks.LockSupport;
/** SignalIngressService production-drain triad (slot sigprod67):
 * regression = a signo byte in the REAL self-pipe (trampoline write
 * fd, no host signal sent) wakes a sigsuspend waiter only when the
 * cap-0-carrier service polls SignalIngressDrain (no production caller
 * existed before); positive = masked does not wake, unmasked settles
 * -1/EINTR, second poll EMPTY; negative = pure/closed no-op, foreign
 * thread cannot steal, null scheduler refuses. Native cases need
 * -Dghcjvm.posi.lib=<libposixsignal> (skipped loud when unset). */
public final class SignalIngress67Check {
  private SignalIngress67Check() {}
  private static final int SENTINEL = 77;
  private static int passed, failed;
  private static Scheduler s; private static SignalIngressService svc;
  private static NativeSegment maskSeg, byteSeg;
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    if (NativeBootstrap.isSignalSelected()) throw new AssertionError("requires fresh VM");
    maskSeg = new NativeSegment(4096); byteSeg = new NativeSegment(16);
    s = new Scheduler(1); s.bindCarrier(0); svc = s.signalIngress;
    try {
      run("negative.null-scheduler", SignalIngress67Check::nullScheduler);
      run("negative.pure-profile-noop", SignalIngress67Check::pureNoop);
      if (System.getProperty("ghcjvm.posi.lib") == null) {
        System.out.println("SKIP native cases: -Dghcjvm.posi.lib unset");
      } else {
        selectNative();
        run("regression.real-pipe-wakes", SignalIngress67Check::realPipeWakes);
        run("positive.masked-then-unmasked", SignalIngress67Check::maskedThenUnmasked);
        run("negative.closed-service-noop", SignalIngress67Check::closedNoop);
      }
    } finally {
      svc.close();
      SignalWaitOps.detach(s);
      maskSeg.close(); byteSeg.close(); s.shutdown();
    }
    System.out.println("sigingress67 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void selectNative() {
    PosixFdOps.selectNativeProfile();
    NativeBootstrap.selectNativeAuxiliary();
    NativeBootstrap.selectSignalNative();
    if (!NativeBootstrap.isSignalSelected()) throw new AssertionError("signal lanes unselected");
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber parkable(Scheduler sc) {
    Fiber f = sc.newFiber(0); f.next = ContinueResume.frame(); f.w[0] = -999L; return f;
  }
  private static void clearMask() { maskSeg.segment().fill((byte) 0); }
  private static void blockSigno(int signo) {
    int bit = signo - 1; long off = bit >>> 3;
    byte cur = maskSeg.segment().get(ValueLayout.JAVA_BYTE, off);
    maskSeg.segment().set(ValueLayout.JAVA_BYTE, off, (byte) (cur | (1 << (bit & 7))));
  }
  private static Fiber park(Scheduler sc) {
    Fiber f = parkable(sc);
    req(PosixSuspendOps.sigsuspendSafe(f, maskSeg.addr(0)) == Abi.BLOCK, "did not park");
    req(SignalWaitOps.waiterCount() >= 1, "waiter not linked");
    return f;
  }
  private static boolean awaitReady(Fiber f) {
    for (int i = 0; i < 8000; i++) {
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.READY && f.waitToken == null) return true;
      LockSupport.parkNanos(1_000_000L);
    }
    return false;
  }
  private static void settledEintr(Fiber f) {
    req(f.w[0] == -1L, "w0=" + f.w[0] + " want -1");
    req(f.deviceErrno == DeviceErrno.EINTR, "errno=" + f.deviceErrno + " want EINTR");
    req(f.waitToken == null, "waitToken not cleared");
  }
  private static void writePipeByte(int signo) {
    byteSeg.segment().set(ValueLayout.JAVA_BYTE, 0L, (byte) signo);
    long n = PosixFdOps.write(PosixSignalOps.pipeWriteFd(), byteSeg.addr(0), 1L);
    req(n == 1L, "pipe write returned " + n);
  }
  private static void nullScheduler() {
    boolean npe = false;
    try { new SignalIngressService(null); }
    catch (NullPointerException e) { npe = true; }
    req(npe, "null scheduler not NPE");
  }
  private static void pureNoop() {
    clearMask();
    Fiber f = park(s);
    DeviceErrno.set(SENTINEL);
    req(svc.pollIngress() == 0, "pure poll delivered");
    req(f.state == FiberState.BLOCKED, "pure poll woke waiter"); req(DeviceErrno.get() == SENTINEL, "errno touched");
    SignalWaitOps.detach(s);
    req(SignalWaitOps.waiterCount() == 0, "detach left waiter");
  }
  private static void realPipeWakes() throws Throwable {
    clearMask();
    Fiber f = park(s);
    writePipeByte(2);
    int[] foreign = {-1};
    Thread t = new Thread(() -> foreign[0] = svc.pollIngress(), "sig67-foreign");
    t.start(); t.join(5000L);
    req(!t.isAlive(), "foreign poll hung");
    req(foreign[0] == 0, "foreign thread drained, returned " + foreign[0]);
    req(f.state == FiberState.BLOCKED, "foreign poll stole the byte/woke waiter");
    DeviceErrno.set(SENTINEL);
    s.pollIngress();
    req(DeviceErrno.get() == SENTINEL, "errno touched");
    req(awaitReady(f), "waiter did not wake from real pipe byte");
    settledEintr(f);
    req(svc.pollIngress() == 0, "second poll phantom delivery");
  }
  private static void maskedThenUnmasked() {
    clearMask(); blockSigno(12);
    Fiber f = park(s);
    writePipeByte(12);
    req(svc.pollIngress() == 1, "masked byte not drained exactly once");
    req(f.state == FiberState.BLOCKED, "masked delivery woke waiter");
    writePipeByte(13);
    req(svc.pollIngress() >= 1, "unmasked byte not drained");
    req(awaitReady(f), "unmasked delivery did not wake");
    settledEintr(f);
  }
  private static void closedNoop() {
    Scheduler s2 = new Scheduler(1);
    SignalIngressService closed = new SignalIngressService(s2);
    closed.close(); closed.close();
    try {
      clearMask();
      Fiber f = park(s2);
      writePipeByte(2);
      req(closed.pollIngress() == 0, "closed service drained"); req(f.state == FiberState.BLOCKED, "closed woke waiter");
      // The byte stays pipe-resident for a live owner; drop it via the
      // live service (no waiter for s2's fiber is settled by signo 2
      // because detach below runs first on this scheduler only).
      SignalWaitOps.detach(s2);
      Fiber active = park(s);
      req(svc.pollIngress() == 1 && awaitReady(active), "live owner did not drain leftover byte");
    } finally {
      SignalWaitOps.detach(s2);
      s2.shutdown();
    }
  }
}
