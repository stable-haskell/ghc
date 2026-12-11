// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
/** INV-QUAL-007 triad, conc007/021/031/034/040 cluster (INV-RTS-001/002):
 * deadlock raises need a truly idle scheduler, a throwTo sender is not an
 * MVar waiter, forkOn caps are floor-mod, cancelled edges never resurrect. */
public final class ConcBlockedWakeupOrderCheck {
  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private ConcBlockedWakeupOrderCheck() {}
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) { passed++; } else { FAILURES.add(name); }
  }
  public static void main(String[] args) throws Exception {
    prematureRaiseWithRunnableWork();
    throwToSenderNotMVarWaiter();
    stmDeadlockStillDelivered();
    forkOnFloorMod();
    edgeAndRefusals();
    if (!FAILURES.isEmpty()) { System.out.println("failed: " + FAILURES); System.exit(1); }
    System.out.println("conc-blocked-wakeup-order-cases " + passed);
  }
  /** Regression: BlockedIndefinitely must not fire while a fiber is runnable. */
  private static void prematureRaiseWithRunnableWork() throws Exception {
    Scheduler s = idleScheduler();
    try {
      Fiber root = parkedOnMVar(s);
      Fiber ready = s.newFiber(0); // runnable work queued behind the block
      Weak.requestPass();
      boolean progressed = s.serviceIdleAllowUserFfi(root);
      check("regression-runnable-no-premature-raise",
          progressed && root.state == FiberState.BLOCKED && root.raised == null,
          "progressed=" + progressed + " state=" + root.state + " raised=" + root.raised);
      check("regression-runnable-ready-untouched",
          ready.state != FiberState.BLOCKED && ready.raised == null, "ready=" + ready.state);
    } finally { finish(s); }
  }
  /** Regression: a parked throwTo sender gets no BlockedIndefinitelyOnMVar. */
  private static void throwToSenderNotMVarWaiter() throws Exception {
    Scheduler s = idleScheduler();
    try {
      Fiber root = parkedOnMVar(s);
      Fiber sender = s.newFiber(0);
      HsException ex = new HsException(HsException.USER, "kill");
      ThrowToBlocker blocker = new ThrowToBlocker(s,
          new MessageThrowTo(root, sender, ex, true),
          new AsyncReq(0L, ex, "test", sender), false);
      ThrowToBlocker.arrangePark(sender, blocker);
      s.block(sender);
      Weak.requestPass();
      s.serviceIdleAllowUserFfi(root);
      check("regression-target-gets-mvar-deadlock",
          root.raised != null && root.raised.payload() instanceof Con, "root=" + root.raised);
      check("regression-sender-not-raised",
          sender.raised == null && sender.state == FiberState.BLOCKED
              && sender.blockedOn == blocker,
          "sender raised=" + sender.raised + " state=" + sender.state);
    } finally { finish(s); }
  }
  /** Positive: a genuinely idle STM waiter still gets BlockedIndefinitelyOnSTM. */
  private static void stmDeadlockStillDelivered() throws Exception {
    Scheduler s = idleScheduler();
    try {
      Fiber root = s.newFiber(0);
      root.next = ContinueResume.frame();
      root.blockedOn = new TVar(null, s.trace);
      root.waitToken = new WaitEdge(WaitEdge.Kind.STM_RETRY,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, root.blockedOn, root, 0L);
      root.state = FiberState.BLOCKED;
      s.block(root);
      Weak.requestPass();
      boolean progressed = s.serviceIdleAllowUserFfi(root);
      check("positive-stm-deadlock-delivered",
          progressed && root.raised != null && root.raised.payload() instanceof Con
              && root.state == FiberState.READY,
          "progressed=" + progressed + " raised=" + root.raised + " state=" + root.state);
    } finally { finish(s); }
  }
  /** Positive/negative forkOn caps: Haskell floor-mod, null refusals fail closed. */
  private static void forkOnFloorMod() {
    Scheduler s = new Scheduler(3);
    try {
      Fiber parent = s.newFiber(0);
      Object action = new Object();
      check("positive-forkOn-neg1-is-cap2", ForkOps.forkOn(parent, -1L, action).fiber.capId == 2, "cap!=2");
      check("positive-forkOn-7-is-cap1", ForkOps.forkOn(parent, 7L, action).fiber.capId == 1, "cap!=1");
      check("positive-forkOn-3-is-cap0", ForkOps.forkOn(parent, 3L, action).fiber.capId == 0, "cap!=0");
      boolean refused = false;
      try { ForkOps.forkOn(null, 0L, action); } catch (IllegalArgumentException expected) { refused = true; }
      check("negative-forkOn-null-parent-refused", refused, "no exception");
    } finally { try { s.unbindCarrier(0); } catch (RuntimeException ignored) { } }
  }
  /** WaitEdge exactly-once: cancel wins forever; awakeUnderLock never resurrects. */
  private static void edgeAndRefusals() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    WaitEdge cancelled = new WaitEdge(WaitEdge.Kind.MVAR,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, new Object(), f, 0L);
    cancelled.tryCancel();
    cancelled.awakeUnderLock();
    check("negative-cancelled-edge-stays-cancelled",
        cancelled.state() == WaitEdge.State.CANCELLED && !cancelled.tryAwake(), "state=" + cancelled.state());
    WaitEdge live = new WaitEdge(WaitEdge.Kind.MVAR,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, new Object(), f, 0L);
    live.awakeUnderLock();
    check("positive-live-edge-awakes-once",
        live.state() == WaitEdge.State.AWAKE && !live.tryAwake() && !live.tryCancel(), "state=" + live.state());
  }
  private static Scheduler idleScheduler() throws Exception {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    s.attachProgram(new Linker(Map.of()));
    s.bindCarrier(0);
    return s;
  }
  private static Fiber parkedOnMVar(Scheduler s) {
    Fiber root = s.newFiber(0);
    root.next = ContinueResume.frame();
    int st = new MVar(s.trace).take(root);
    if (st != Abi.BLOCK || root.state != FiberState.BLOCKED) {
      throw new IllegalStateException("MVar park failed st=" + st);
    }
    return root;
  }
  private static void finish(Scheduler s) {
    try { s.unbindCarrier(0); } catch (RuntimeException ignored) { }
    Weak.resetForTest();
    System.clearProperty("ghcjvm.allowUserFfi");
  }
}
