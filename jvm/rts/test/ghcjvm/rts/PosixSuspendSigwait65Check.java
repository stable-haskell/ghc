// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.lang.foreign.ValueLayout;
import java.util.ArrayList;
import java.util.concurrent.locks.LockSupport;
/** SignalWaitOps sigsuspend triad (slot sigwait65) through the public
 * sigsuspendSafe leg: regression = the unbounded SafeIo worker leg is gone
 * (park returns BLOCK with the snapshot lease released and no worker
 * occupied; only a delivered unmasked signo wakes, masked/SIGKILL-bit
 * semantics follow the snapshot); positive = FIFO wake, snapshot
 * immutability, EINTR landing; negative = corrupt signi refuse, faults
 * pre-park, detach drops waiters. SIGSTOP/SIGCONT host pinning triad
 * (independent expected constants): regression = Darwin SIGSTOP (17)
 * blocked by a fixed Linux 19 and SIGCONT (19) treated unblockable;
 * positive = host SIGSTOP wakes despite its mask bit; negative =
 * host SIGCONT masked stays parked and the nsig bound still refuses.
 * Deliveries use the ingress dispatch
 * seam with synthetic pipe bytes — no host signal is ever sent.
 * Run: timeout 120 java --enable-native-access=ALL-UNNAMED -cp <classes> ghcjvm.rts.PosixSuspendSigwait65Check */
public final class PosixSuspendSigwait65Check {
  private PosixSuspendSigwait65Check() {}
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
  private static Fiber park() {
    Fiber f = fiber();
    int rc = PosixSuspendOps.sigsuspendSafe(f, seg.addr(0));
    check("park.blocks", rc == Abi.BLOCK && f.state == FiberState.BLOCKED, "rc=" + rc);
    return f;
  }
  private static void maskedThenUnmasked() {
    clearMask(); blockSigno(10);
    Fiber f = park();
    check("masked.no-wake", !SignalWaitOps.onDeliveredSigno(10) && stillBlocked(f), "masked signo woke");
    check("unmasked.wakes", SignalWaitOps.onDeliveredSigno(12), "unmasked signo refused");
    check("unmasked.settles-eintr", awaitReady(f) && f.w[0] == -1L
        && f.deviceErrno == DeviceErrno.EINTR, "w0=" + f.w[0] + " errno=" + f.deviceErrno);
  }
  private static void snapshotImmutableAndSigkill() {
    clearMask();
    Fiber f = park();
    blockSigno(10); blockSigno(SignalWaitOps.SIGKILL);
    check("snapshot.ignores-later-writes", SignalWaitOps.onDeliveredSigno(10), "post-park write leaked");
    check("snapshot.settles", awaitReady(f) && f.w[0] == -1L, "w0=" + f.w[0]);
    clearMask(); blockSigno(SignalWaitOps.SIGKILL);
    Fiber g = park();
    check("sigkill.unblockable", SignalWaitOps.onDeliveredSigno(SignalWaitOps.SIGKILL), "SIGKILL bit blocked");
    check("sigkill.settles", awaitReady(g) && g.w[0] == -1L, "w0=" + g.w[0]);
  }
  private static byte[] maskWith(int signo) {
    byte[] m = new byte[16];
    int bit = signo - 1;
    m[bit >>> 3] = (byte) (1 << (bit & 7));
    return m;
  }
  private static void sigstopSigcontMask() {
    // Independent platform expected constants (os.name pinning, not the
    // production nsig() derivation): Darwin SIGSTOP=17/SIGCONT=19 with
    // nsig 32; Linux SIGSTOP=19/SIGCONT=18 with nsig 65.
    String os = System.getProperty("os.name", "");
    boolean darwin = os.startsWith("Mac");
    int expectedSigstop = darwin ? 17 : 19;
    int expectedSigcont = darwin ? 19 : 18;
    int bound = SignalHandlerStore.nsig();
    check("sigstop.bound-intact", bound == (darwin ? 32 : 65), "nsig=" + bound);
    check("sigstop.mask-ignored",
        !SignalWaitOps.maskContains(maskWith(expectedSigstop), expectedSigstop),
        "host SIGSTOP treated as blockable");
    check("sigcont.mask-respected",
        SignalWaitOps.maskContains(maskWith(expectedSigcont), expectedSigcont),
        "host SIGCONT treated as unblockable");
    SignalWaitOps.detach(sched);
    check("sigstop.clean-start", SignalWaitOps.waiterCount() == 0
        && SignalWaitOps.pendingMask() == 0L, "stale waiter/pending at start");
    // Positive/regression: host SIGSTOP wakes despite its mask bit set.
    clearMask(); blockSigno(expectedSigstop);
    Fiber f = park();
    boolean stopWoke = SignalWaitOps.onDeliveredSigno(expectedSigstop);
    check("sigstop.positive-unblockable", stopWoke, "masked host SIGSTOP did not wake");
    if (stopWoke) {
      check("sigstop.settles", awaitReady(f) && f.w[0] == -1L, "w0=" + f.w[0]);
    } else {
      SignalWaitOps.detach(sched);
    }
    check("sigstop.no-pollution", SignalWaitOps.pendingMask() == 0L
        && SignalWaitOps.waiterCount() == 0, "pending/waiter leaked after SIGSTOP leg");
    // Negative: host SIGCONT is blockable, so a masked delivery pends
    // without waking; an unmasked delivery then settles the waiter.
    clearMask(); blockSigno(expectedSigcont);
    Fiber g = park();
    long pendingBefore = SignalWaitOps.pendingMask();
    boolean contWoke = SignalWaitOps.onDeliveredSigno(expectedSigcont);
    check("sigcont.negative-masked", !contWoke && stillBlocked(g)
        && SignalWaitOps.pendingMask() == (pendingBefore | (1L << (expectedSigcont - 1))),
        "masked host SIGCONT woke or did not pend, woke=" + contWoke);
    boolean settled = SignalWaitOps.onDeliveredSigno(12);
    check("sigcont.unmasked-settles", settled && awaitReady(g) && g.w[0] == -1L,
        "unmasked signo refused, w0=" + g.w[0]);
    check("sigcont.no-pollution", SignalWaitOps.pendingMask() == 0L
        && SignalWaitOps.waiterCount() == 0, "pending/waiter leaked after SIGCONT leg");
    // Negative: the signal-table bound still refuses at nsig(), cleanly.
    boolean refusedBound = false;
    try { SignalWaitOps.onDeliveredSigno(bound); }
    catch (IllegalStateException e) { refusedBound = e.getMessage().startsWith("REFUSED:"); }
    check("neg.bound-refused", refusedBound && SignalWaitOps.pendingMask() == 0L
        && SignalWaitOps.waiterCount() == 0, "signo==nsig() accepted or polluted");
    SignalWaitOps.detach(sched);
  }
  private static void fifoAndCancel() {
    clearMask();
    Fiber a = park(), b = park();
    Object tokenA = a.waitToken;
    CancelResult live;
    synchronized (RtsLock.LOCK) { live = SignalWaitOps.LANE.cancel(a, tokenA); }
    check("cancel.live-not-interruptible", live == CancelResult.NOT_INTERRUPTIBLE
        && SignalWaitOps.waiterCount() == 2, "cr=" + live);
    SignalWaitOps.onDeliveredSigno(2);
    check("fifo.first-wakes", awaitReady(a) && a.w[0] == -1L, "a w0=" + a.w[0]);
    check("fifo.second-stays", stillBlocked(b), "second waiter woke early");
    CancelResult after;
    synchronized (RtsLock.LOCK) { after = SignalWaitOps.LANE.cancel(a, tokenA); }
    check("cancel.settled-lost", after == CancelResult.LOST, "cr=" + after);
    SignalWaitOps.onDeliveredSigno(2);
    check("fifo.second-wakes-next", awaitReady(b) && b.w[0] == -1L, "b w0=" + b.w[0]);
  }
  private static void negativesAndDetach() {
    boolean refusedZero = false;
    try { SignalWaitOps.onDeliveredBytes(new byte[] {0}); }
    catch (IllegalStateException e) { refusedZero = e.getMessage().startsWith("REFUSED:"); }
    check("neg.corrupt-signo-refused", refusedZero, "signo 0 accepted");
    check("neg.no-waiter-no-claim", !SignalWaitOps.onDeliveredSigno(2), "phantom wake");
    clearMask();
    Fiber f = park();
    check("detach.pending-before", SignalWaitOps.hasPendingFor(sched), "no pending");
    SignalWaitOps.detach(sched);
    check("detach.drops-waiter", SignalWaitOps.waiterCount() == 0
        && !SignalWaitOps.hasPendingFor(sched), "waiter survived detach");
    check("detach.no-phantom-wake", !SignalWaitOps.onDeliveredSigno(2), "detached waiter woke");
  }
  public static void main(String[] args) {
    seg = new NativeSegment(4096);
    sched = new Scheduler(1);
    try {
      maskedThenUnmasked();
      snapshotImmutableAndSigkill();
      sigstopSigcontMask();
      fifoAndCancel();
      negativesAndDetach();
    } finally {
      SignalWaitOps.detach(sched);
      seg.close();
      sched.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("PosixSuspendSigwait65Check: FAIL " + FAILURES);
      System.exit(1);
    }
    System.out.println("PosixSuspendSigwait65Check: ok");
  }
}
