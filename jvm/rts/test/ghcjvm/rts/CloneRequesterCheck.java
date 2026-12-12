// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
/** Triad for requester-captured clone delivery failures (cloneaudit34 finding 2):
 * full/bad-info/corrupt delivery raises on the captured requester via the established
 * mask-aware MessageThrowTo leg (pre-existing blockedIndefinitelyOnMVar payload, no
 * fabricated type), never faults the read-only target, never publishes to the reply
 * MVar; valid delivery (incl. DONE target) still publishes the boxed snapshot. */
public final class CloneRequesterCheck {
  private CloneRequesterCheck() {}
  private static int failures;
  private static final Info SNAPSHOT_INFO =
      Info.constructor("ghc-internal:GHC.Internal.Stack.CloneStack.StackSnapshot", 1,
          new byte[] {Abi.REP_REF});
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }
  private static Fiber fiber(Scheduler sched, int id) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    f.pushInfo(Stop.frame(0, 1));
    f.scheduler = sched;
    f.capId = sched == null ? -1 : 0;
    f.id = id;
    return f;
  }
  private static boolean raisedOn(Message msg, Fiber r) {
    return msg instanceof MessageThrowTo th && th.target() == r && th.sender() == r
        && th.maskAware() && th.exception() != null
        && th.exception().payload() == RtsExceptions.blockedIndefinitelyOnMVar();
  }
  private static Object takeBack(MVar mv) {
    Fiber reader = new Fiber(50_000, 1024, false);
    reader.r[0] = null;
    return mv.take(reader) == Abi.CONTINUE ? reader.r[0] : null;
  }
  private static boolean isBoxed(Object v) {
    return v instanceof Con.R1 r1 && r1.info == SNAPSHOT_INFO
        && r1.r0 instanceof StackClone.Snapshot s && s.framesBottomFirst().size() == 1;
  }
  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    regressionFullCell();
    positiveCaptureAndSuccess();
    positiveDoneTarget();
    negativeBadInfo();
    negativeCorrupt();
    negativeQuietEdges();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("clone-requester-check ok");
  }
  private static void regressionFullCell() {
    Scheduler sched = new Scheduler(1);
    Fiber requester = fiber(sched, 7);
    MVar mv = new MVar();
    check("clonereq: seed full", mv.tryPutDirect(new Fiber(50_000, 1024, false), "orig") == 1L, "");
    Fiber target = fiber(null, 0);
    boolean ok = StackClone.deliverClone(target,
        new StackClone.CloneRequest(mv, SNAPSHOT_INFO, requester));
    check("clonereq: full false+target unfaulted", !ok && target.faultMessage() == null,
        "ok=" + ok + " fault=" + target.faultMessage());
    check("clonereq: full resident kept", "orig".equals(takeBack(mv)), "resident changed");
    Message msg = sched.caps.get(0).inbox.pollFirst();
    check("clonereq: full raises requester", raisedOn(msg, requester), "msg=" + msg);
  }
  private static void positiveCaptureAndSuccess() {
    Scheduler sched = new Scheduler(1);
    Fiber target = fiber(sched, 1);
    Fiber sender = fiber(sched, 2);
    MVar mv = new MVar();
    int st = StackClone.sendCloneStackMessageOrFault(sender, ThreadId.forFiber(target),
        StablePtrOps.make(mv), SNAPSHOT_INFO);
    check("clonereq: send RETURN", st == Abi.RETURN && sender.faultMessage() == null, "st=" + st);
    Message msg = sched.caps.get(0).inbox.pollFirst();
    check("clonereq: request captures sender", msg instanceof MessageWakeup w
        && w.token() instanceof StackClone.CloneRequest req && req.requester() == sender
        && req.mvar() == mv, "msg=" + msg);
    boolean ok = StackClone.deliverClone(fiber(null, 0),
        new StackClone.CloneRequest(mv, SNAPSHOT_INFO, sender));
    check("clonereq: success publishes boxed", ok && isBoxed(takeBack(mv)), "ok=" + ok);
    check("clonereq: success posts no raise", sched.caps.get(0).inbox.isEmpty(), "inbox nonempty");
  }
  private static void positiveDoneTarget() {
    Fiber done = fiber(null, 0);
    done.state = FiberState.DONE;
    MVar mv = new MVar();
    boolean ok = StackClone.deliverClone(done, new StackClone.CloneRequest(mv, SNAPSHOT_INFO, null));
    check("clonereq: DONE success publishes", ok && isBoxed(takeBack(mv))
        && done.faultMessage() == null, "ok=" + ok);
  }
  private static void negativeBadInfo() {
    Scheduler sched = new Scheduler(1);
    Fiber requester = fiber(sched, 8);
    Fiber target = fiber(null, 0);
    MVar mv = new MVar();
    boolean ok = StackClone.deliverClone(target, new StackClone.CloneRequest(mv, null, requester));
    check("clonereq: bad-info false+unfaulted+empty", !ok && target.faultMessage() == null
        && mv.isEmpty(), "ok=" + ok);
    Message msg = sched.caps.get(0).inbox.pollFirst();
    check("clonereq: bad-info raises requester", raisedOn(msg, requester), "msg=" + msg);
  }
  private static void negativeCorrupt() {
    Scheduler sched = new Scheduler(1);
    Fiber requester = fiber(sched, 9);
    Fiber target = fiber(null, 0);
    if (!target.reserve(0, 1)) {
      throw new AssertionError("reserve");
    }
    target.pushR(new Object());
    MVar mv = new MVar();
    sched.bindCarrier(0);
    try {
      requester.next = ContinueResume.frame();
      check("clonereq: parked", mv.take(requester) == Abi.BLOCK && mv.waiters() == 1, "");
      boolean ok = StackClone.deliverClone(target,
          new StackClone.CloneRequest(mv, SNAPSHOT_INFO, requester));
      check("clonereq: corrupt false+unfaulted+empty", !ok && target.faultMessage() == null
          && mv.isEmpty(), "ok=" + ok);
      Message msg = sched.caps.get(0).inbox.peekFirst();
      check("clonereq: corrupt raises requester", raisedOn(msg, requester), "msg=" + msg);
      sched.caps.get(0).drainInbox();
      check("clonereq: take cancelled and requester awakened", mv.waiters() == 0
          && requester.blockedOn == null && requester.state == FiberState.READY
          && requester.raised != null && requester.raised.payload() == RtsExceptions.blockedIndefinitelyOnMVar(),
          "state=" + requester.state + " waiters=" + mv.waiters() + " raised=" + requester.raised);
    } finally {
      sched.unbindCarrier(0);
    }
  }
  private static void negativeQuietEdges() {
    Scheduler sched = new Scheduler(1);
    Fiber doneRequester = fiber(sched, 10);
    doneRequester.state = FiberState.DONE;
    Fiber target = fiber(null, 0);
    boolean ok = StackClone.deliverClone(target,
        new StackClone.CloneRequest(new MVar(), null, doneRequester));
    check("clonereq: bad-info delivery to DONE requester quiet", !ok && target.faultMessage() == null
        && sched.caps.get(0).inbox.isEmpty(), "ok=" + ok);
    Fiber legacyTarget = fiber(null, 0);
    boolean legacyOk = StackClone.deliverClone(legacyTarget,
        new StackClone.CloneRequest(new MVar(), null));
    check("clonereq: legacy no-waiter quiet", !legacyOk && legacyTarget.faultMessage() == null,
        "ok=" + legacyOk);
  }
}
