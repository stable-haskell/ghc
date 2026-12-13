// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.foreign.ValueLayout;
import java.util.ArrayList;
import java.util.concurrent.locks.LockSupport;
/** SignalWaitOps masked-pending triad (slot sigmask67) through the public
 * sigsuspendSafe leg: regression = a delivery in the snapshot->park window
 * (signo delivered before any waiter links, raised-while-blocked) pends in
 * the bounded set and settles the next unmasked waiter at park, instead of
 * being dropped forever; positive = masked delivery retained+reported,
 * restore-settle clears it, duplicates coalesce to one bit; negative =
 * corrupt signi refuse without touching pending, masked waiter never
 * spuriously wakes, detach clears stale pending. No host signal is sent;
 * deliveries use the ingress dispatch seam. No writes outside temp fixtures.
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.SignalMask67Check */
public final class SignalMask67Check {
  private SignalMask67Check() {}
  private static final ArrayList<String> FAILURES = new ArrayList<>();
  private static Scheduler sched;
  private static NativeSegment seg;
  private static void check(String n, boolean ok, String d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + (ok ? "" : ": " + d));
    if (!ok) FAILURES.add(n);
  }
  private static Fiber fiber() {
    Fiber f = sched.newFiber(0); f.next = ContinueResume.frame(); f.w[0] = -999L; return f;
  }
  private static boolean awaitReady(Fiber f) {
    for (int i = 0; i < 8000; i++) {
      sched.caps.get(0).drainInbox();
      if (f.state == FiberState.READY && f.waitToken == null) return true;
      LockSupport.parkNanos(1_000_000L);
    }
    return false;
  }
  private static boolean stillBlocked(Fiber f) {
    for (int i = 0; i < 100; i++) {
      sched.caps.get(0).drainInbox();
      if (f.state != FiberState.BLOCKED || f.waitToken == null) return false;
      LockSupport.parkNanos(1_000_000L);
    }
    return true;
  }
  private static void clearMask() { seg.segment().fill((byte) 0); }
  private static void blockSigno(int signo) {
    int bit = signo - 1;
    long off = bit >>> 3;
    byte cur = seg.segment().get(ValueLayout.JAVA_BYTE, off);
    seg.segment().set(ValueLayout.JAVA_BYTE, off, (byte) (cur | (1 << (bit & 7))));
  }
  private static long bit(int signo) { return 1L << (signo - 1); }
  private static void reset() { SignalWaitOps.detach(sched); clearMask(); }
  private static Fiber park() {
    Fiber f = fiber();
    int rc = PosixSuspendOps.sigsuspendSafe(f, seg.addr(0));
    check("park.blocks", rc == Abi.BLOCK && f.state == FiberState.BLOCKED, "rc=" + rc);
    return f;
  }
  private static void windowRegression() {
    reset();
    check("window.pends", !SignalWaitOps.onDeliveredSigno(12)
        && SignalWaitOps.pendingMask() == bit(12), "delivery before park dropped");
    Fiber f = park();
    check("window.settles-at-park", awaitReady(f) && f.w[0] == -1L
        && f.deviceErrno == DeviceErrno.EINTR, "w0=" + f.w[0] + " errno=" + f.deviceErrno);
    check("window.pending-consumed", SignalWaitOps.pendingMask() == 0L, "bit retained");
  }
  private static void maskedPending() {
    reset(); blockSigno(10);
    Fiber f = park();
    check("masked.retained", !SignalWaitOps.onDeliveredSigno(10)
        && SignalWaitOps.pendingMask() == bit(10) && stillBlocked(f), "masked dropped/woke");
    check("masked.w0-untouched", f.w[0] == -999L, "w0=" + f.w[0]);
    check("masked.unmasked-settles", SignalWaitOps.onDeliveredSigno(12), "unmasked refused");
    check("masked.settles", awaitReady(f) && f.w[0] == -1L, "w0=" + f.w[0]);
    check("masked.restore-clears", SignalWaitOps.pendingMask() == 0L, "restore bit retained");
  }
  private static void pendingBlockedAtPark() {
    reset();
    SignalWaitOps.onDeliveredSigno(15);
    blockSigno(15);
    Fiber f = park();
    check("blockedpark.retained", stillBlocked(f)
        && SignalWaitOps.pendingMask() == bit(15), "pending leaked into masked waiter");
    SignalWaitOps.onDeliveredSigno(2);
    check("blockedpark.settles-other", awaitReady(f) && f.w[0] == -1L, "w0=" + f.w[0]);
    check("blockedpark.cleared", SignalWaitOps.pendingMask() == 0L, "bit retained after settle");
  }
  private static void coalesceAndNegatives() {
    reset();
    SignalWaitOps.onDeliveredSigno(10); SignalWaitOps.onDeliveredSigno(10);
    check("dup.coalesced", SignalWaitOps.pendingMask() == bit(10), "unbounded duplicates");
    boolean refused = false;
    try { SignalWaitOps.onDeliveredSigno(0); }
    catch (IllegalStateException e) { refused = e.getMessage().startsWith("REFUSED:"); }
    check("neg.zero-refused", refused && SignalWaitOps.pendingMask() == bit(10), "corrupt pended");
    refused = false;
    try { SignalWaitOps.onDeliveredSigno(SignalHandlerStore.nsig()); }
    catch (IllegalStateException e) { refused = e.getMessage().startsWith("REFUSED:"); }
    check("neg.bound-refused", refused && SignalWaitOps.pendingMask() == bit(10), "bound pended");
    SignalWaitOps.detach(sched);
    check("neg.detach-clears-stale", SignalWaitOps.pendingMask() == 0L, "stale pending survived");
    Fiber f = park();
    check("neg.no-stale-wake", stillBlocked(f) && f.w[0] == -999L, "stale bit woke waiter");
    check("neg.live-delivery-settles", SignalWaitOps.onDeliveredSigno(10)
        && awaitReady(f) && f.w[0] == -1L, "live delivery refused");
  }
  public static void main(String[] args) {
    seg = new NativeSegment(4096);
    sched = new Scheduler(1);
    try {
      windowRegression(); maskedPending(); pendingBlockedAtPark(); coalesceAndNegatives();
    } finally {
      SignalWaitOps.detach(sched);
      seg.close();
      sched.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("SignalMask67Check: FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("SignalMask67Check: ok");
  }
}
