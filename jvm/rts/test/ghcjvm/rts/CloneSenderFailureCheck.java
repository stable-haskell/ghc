// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Triad for the terminal clone helpers ({@link StackClone#cloneMyStackOrFault}
 * and {@link StackClone#sendCloneStackMessageOrFault}; clonefail35,
 * audit34 findings 1+3).
 *
 * <p>Regression: snapshot failures and sender refusals previously escaped
 * as raw exceptions. Positive: valid capture/sends return {@link Abi#RETURN}.
 * Negative: corrupt own stack and every invalid sender shape return
 * {@link Abi#FAULT} recorded on the sender/owner fiber, nothing posted.
 */
public final class CloneSenderFailureCheck {
  private CloneSenderFailureCheck() {}

  private static int failures;

  private static final Info SNAPSHOT_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Stack.CloneStack.StackSnapshot",
          1,
          new byte[] {Abi.REP_REF});

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static Fiber plainFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber targetFiber(Scheduler sched) {
    Fiber f = plainFiber();
    f.scheduler = sched;
    f.capId = 0;
    f.id = 1;
    return f;
  }

  public static void main(String[] args) {
    ownValidReturns();
    ownCorruptFaults();
    senderValidPosts();
    senderRefusalsFault();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("clone-sender-failure-check ok");
  }

  private static void ownValidReturns() {
    Fiber f = plainFiber();
    int st = StackClone.cloneMyStackOrFault(f);
    check("clonefail35: own valid RETURN+snapshot+no fault",
        st == Abi.RETURN && f.r[0] instanceof StackClone.Snapshot && f.faultMessage() == null,
        "st=" + st + " r[0]=" + f.r[0]);
  }

  private static void ownCorruptFaults() {
    // Exact regression: non-Info top makes snapshot throw
    // CloneFailedException(CORRUPT_EXTENT); it must become FAULT, not escape.
    Fiber f = plainFiber();
    if (!f.reserve(0, 1)) {
      throw new AssertionError("reserve");
    }
    f.pushR(new Object());
    int st;
    try {
      st = StackClone.cloneMyStackOrFault(f);
    } catch (RuntimeException e) {
      check("clonefail35: corrupt own no escape", false, "escaped " + e);
      return;
    }
    String fault = f.faultMessage();
    check("clonefail35: corrupt own FAULT+recorded", st == Abi.FAULT
        && fault != null && fault.contains("CORRUPT_EXTENT"), "st=" + st + " fault=" + fault);
    check("clonefail35: corrupt own no snapshot staged", f.r[0] == null, "r[0]=" + f.r[0]);
  }

  private static void senderValidPosts() {
    Scheduler sched = new Scheduler(1);
    Fiber target = targetFiber(sched);
    ThreadId tid = ThreadId.forFiber(target);
    MVar mv = new MVar();
    Object ptr = StablePtrOps.make(mv);
    Fiber sender = plainFiber();
    int st = StackClone.sendCloneStackMessageOrFault(sender, tid, ptr, SNAPSHOT_INFO);
    check("clonefail35: sender valid RETURN+no fault",
        st == Abi.RETURN && sender.faultMessage() == null, "st=" + st);
    Message msg = sched.caps.get(0).inbox.pollFirst();
    boolean posted = msg instanceof MessageWakeup w
        && w.token() instanceof StackClone.CloneRequest req
        && req.mvar() == mv && req.snapshotInfo() == SNAPSHOT_INFO;
    check("clonefail35: sender valid posts request to owner inbox", posted, "msg=" + msg);
  }

  private static void senderRefusalsFault() {
    Scheduler sched = new Scheduler(1);
    Fiber target = targetFiber(sched);
    ThreadId tid = ThreadId.forFiber(target);
    Object ptr = StablePtrOps.make(new MVar());
    Object badPtr = StablePtrOps.make(new Object());

    expectSenderFaultOn("bad info", null, ptr, null, "StackSnapshot");
    expectSenderFaultOn("non-ThreadId carrier", new Object(), ptr, SNAPSHOT_INFO, "ThreadId");
    expectSenderFaultOn("non-MVar stable pointer", tid, badPtr, SNAPSHOT_INFO, "MVar");

    // Scheduler-less target: holder minted while owned, then unowned.
    Fiber orphan = targetFiber(sched);
    ThreadId orphanTid = ThreadId.forFiber(orphan);
    orphan.scheduler = null;
    expectSenderFaultOn("scheduler-less target", orphanTid, ptr, SNAPSHOT_INFO, "no scheduler");

    // Bad-capability posting: valid carriers, capId outside the scheduler.
    Fiber badCap = targetFiber(sched);
    ThreadId badCapTid = ThreadId.forFiber(badCap);
    badCap.capId = 999;
    expectSenderFaultOn("bad-cap posting", badCapTid, ptr, SNAPSHOT_INFO, "bad capId");

    check("clonefail35: refusals post nothing", sched.caps.get(0).inbox.isEmpty(),
        "inbox=" + sched.caps.get(0).inbox);
  }

  private static void expectSenderFaultOn(String what, Object tidCarrier, Object ptr, Info info,
      String needle) {
    // Exact regression: sendCloneStackMessage threw IllegalStateException
    // (and postToOwner threw on bad cap); the terminal helper must fault.
    Fiber sender = plainFiber();
    int st;
    try {
      st = StackClone.sendCloneStackMessageOrFault(sender, tidCarrier, ptr, info);
    } catch (RuntimeException e) {
      check("clonefail35: " + what + " no escape", false, "escaped " + e);
      return;
    }
    check("clonefail35: " + what + " FAULT", st == Abi.FAULT, "st=" + st);
    String fault = sender.faultMessage();
    check("clonefail35: " + what + " sender fault recorded",
        fault != null && fault.contains(needle), "fault=" + fault);
  }
}
