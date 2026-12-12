// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Triad for other-thread clone delivery ({@link StackClone#deliverClone}):
 * regression (raw snapshot via the sync-only lane; fabricated empty snapshot
 * for DONE targets; parked taker stranded), positive (boxed canonical
 * {@code StackSnapshot} published to an empty cell, handed to a parked
 * taker, and cloned from a DONE target's real final stack), negative (full
 * cell and non-canonical constructor info fail closed with no publication).
 * Runs without the fast-runtime gate, which is exactly the sync-only flaw:
 * delivery must succeed whether or not {@code tryPutSyncFast} would fire.
 */
public final class CloneDeliveryCheck {
  private CloneDeliveryCheck() {}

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

  private static Fiber targetFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1024, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static boolean isBoxedSnapshot(Object v, int frames) {
    return v instanceof Con.R1 r1
        && r1.info == SNAPSHOT_INFO
        && r1.r0 instanceof StackClone.Snapshot s
        && s.framesBottomFirst().size() == frames;
  }

  private static Object takeBack(MVar mv) {
    Fiber reader = new Fiber(50_000, 1024, false);
    reader.r[0] = null;
    int st = mv.take(reader);
    return st == Abi.CONTINUE ? reader.r[0] : null;
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    emptyCellPublishesBoxed();
    parkedTakerReceivesHandoff();
    doneTargetClonesRealStack();
    fullCellFailsClosed();
    badInfoFailsClosed();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("clone-delivery-check ok");
  }

  private static void emptyCellPublishesBoxed() {
    MVar mv = new MVar();
    boolean ok = StackClone.deliverClone(targetFiber(), new StackClone.CloneRequest(mv, SNAPSHOT_INFO));
    check("clonepub: empty-cell deliver true", ok, "deliverClone=false");
    Object v = takeBack(mv);
    check("clonepub: boxed canonical snapshot", isBoxedSnapshot(v, 1), "v=" + v);
    check("clonepub: cell empty after take", mv.isEmpty(), "isEmpty=false");
  }

  private static void parkedTakerReceivesHandoff() {
    Scheduler sched = new Scheduler(1);
    Capability cap = sched.caps.get(0);
    Fiber taker = new Fiber(50_000, 1 << 16, false);
    taker.scheduler = sched;
    taker.capId = 0;
    taker.mountedCap = cap;
    taker.pushInfo(Stop.frame(0, 1));
    taker.next = ContinueResume.frame();
    MVar mv = new MVar();
    int parkSt = mv.take(taker);
    check("clonepub: taker parks", parkSt == Abi.BLOCK && taker.blockedOn == mv, "st=" + parkSt);
    boolean ok = StackClone.deliverClone(targetFiber(), new StackClone.CloneRequest(mv, SNAPSHOT_INFO));
    check("clonepub: handoff deliver true", ok, "deliverClone=false");
    Object v = taker.readHandoffRef(0);
    check("clonepub: parked taker owns boxed value", isBoxedSnapshot(v, 1), "v=" + v);
    check("clonepub: cell empty after handoff", mv.isEmpty(), "isEmpty=false");
  }

  private static void doneTargetClonesRealStack() {
    Fiber done = targetFiber();
    done.state = FiberState.DONE;
    MVar mv = new MVar();
    boolean ok = StackClone.deliverClone(done, new StackClone.CloneRequest(mv, SNAPSHOT_INFO));
    check("clonepub: DONE deliver true", ok, "deliverClone=false");
    Object v = takeBack(mv);
    check("clonepub: DONE clones real final stack", isBoxedSnapshot(v, 1), "v=" + v);
  }

  private static void fullCellFailsClosed() {
    Fiber seeder = new Fiber(50_000, 1024, false);
    MVar mv = new MVar();
    check("clonepub: seed full", mv.tryPutDirect(seeder, "orig") == 1L, "");
    Fiber target = targetFiber();
    Fiber requester = targetFiber();
    boolean ok = StackClone.deliverClone(target, new StackClone.CloneRequest(mv, SNAPSHOT_INFO, requester));
    check("clonepub: full deliver false", !ok, "deliverClone=true");
    check("clonepub: target stays healthy", target.faultMessage() == null, target.faultMessage());
    String fault = requester.faultMessage();
    check("clonepub: full faults requester", fault != null && fault.contains("full"), "fault=" + fault);
    Object kept = takeBack(mv);
    check("clonepub: resident value kept", "orig".equals(kept), "kept=" + kept);
  }

  private static void badInfoFailsClosed() {
    MVar mv = new MVar();
    Fiber target = targetFiber();
    Fiber requester = targetFiber();
    boolean ok = StackClone.deliverClone(target, new StackClone.CloneRequest(mv, null, requester));
    check("clonepub: null-info deliver false", !ok, "deliverClone=true");
    check("clonepub: target stays healthy", target.faultMessage() == null, target.faultMessage());
    String fault = requester.faultMessage();
    check("clonepub: null-info faults", fault != null && fault.contains("constructor"), "fault=" + fault);
    check("clonepub: null-info publishes nothing", mv.isEmpty(), "isEmpty=false");

    Info wrong = Info.constructor("Wrong", 2, new byte[] {Abi.REP_INT});
    boolean refused = false;
    try {
      StackClone.sendCloneStackMessage(null, null, wrong);
    } catch (IllegalStateException e) {
      refused = e.getMessage() != null && e.getMessage().contains("StackSnapshot");
    }
    check("clonepub: send refuses wrong-shape info", refused, "no refusal");

    refused = false;
    try {
      StackClone.sendCloneStackMessage(null, null, null);
    } catch (IllegalStateException e) {
      refused = true;
    }
    check("clonepub: send refuses null info", refused, "no refusal");
  }
}
