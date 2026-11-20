// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 33J Gate-1 check: {@link Info#mvarTakeResumable} precomputation,
 * {@link MVar#tryPutSyncFast} contended monitor-skip fix, {@code mountedCap}
 * {@code inboxPending} fast read, and {@code SP_SINGLE_CAPABILITY} uncontended
 * release-store fast paths across {@code MVar} operations.
 */
public final class Wave33JMVarSingleCapAndSyncFastCheck {
  private Wave33JMVarSingleCapAndSyncFastCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  public static void main(String[] args) {
    failures = 0;
    checkMVarTakeResumableFlags();
    checkSingleCapUncontendedAndNullPayload();
    checkContendedTryPutSyncFastAndInboxGate();
    checkInvalidationFallback();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("wave33j-mvar-single-cap-and-sync-fast-cases ok");
  }

  private static void checkMVarTakeResumableFlags() {
    check("w33j: Stop is mvarTakeResumable", Stop.frame(0, 1).mvarTakeResumable, "");
    check("w33j: ThunkUpdate is mvarTakeResumable", ThunkUpdate.frame().mvarTakeResumable, "");
    check("w33j: CatchFrame is mvarTakeResumable", CatchFrame.frame().mvarTakeResumable, "");
    check("w33j: MaskFrame is mvarTakeResumable", MaskFrame.frame().mvarTakeResumable, "");
    check("w33j: UnderflowFrame is mvarTakeResumable", UnderflowFrame.frame().mvarTakeResumable, "");
    check("w33j: ContinueResume is not mvarTakeResumable",
        !ContinueResume.frame().mvarTakeResumable, "");
    check("w33j: MVarPutResume is not mvarTakeResumable",
        !MVarPutResume.frame().mvarTakeResumable, "");
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static void checkSingleCapUncontendedAndNullPayload() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Capability cap = sched.caps.get(0);
    Fiber f = mounted(sched, cap);
    MVar mv = new MVar();
    for (int i = 0; i < 500; i++) {
      Object val = (i % 7 == 0) ? null : Integer.valueOf(i);
      f.r[1] = val;
      check("w33j: put[" + i + "]", mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
      check("w33j: read[" + i + "]", mv.read(f) == Abi.CONTINUE && f.r[0] == val, "");
      check("w33j: take[" + i + "]", mv.take(f) == Abi.CONTINUE && f.r[0] == val && mv.isEmpty(), "");
      check("w33j: tryTake empty[" + i + "]", mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L, "");
      check("w33j: tryPutDirect[" + i + "]", mv.tryPutDirect(f, val) == 1L && mv.isFull(), "");
      check("w33j: tryTake full[" + i + "]",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && f.r[0] == val && mv.isEmpty(), "");
    }
    boolean fast = Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime");
    if (fast) {
      check("w33j: tryPutSyncFast hit", mv.tryPutSyncFast(f, "hello"), "");
      check("w33j: tryReadSyncFast hit", "hello".equals(mv.tryReadSyncFast(f)), "");
      check("w33j: tryTakeSyncFast hit", "hello".equals(mv.tryTakeSyncFast(f)), "");
      check("w33j: tryTakeSyncFast miss on empty", mv.tryTakeSyncFast(f) == MVar.FAST_MISS, "");
    }
  }

  private static void checkContendedTryPutSyncFastAndInboxGate() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Capability cap = sched.caps.get(0);
    Fiber taker = mounted(sched, cap);
    taker.pushInfo(Stop.frame(0, 1));
    taker.next = ContinueResume.frame();
    MVar mv = new MVar();
    int parkSt = mv.take(taker);
    check("w33j: taker parks on empty MVar", parkSt == Abi.BLOCK && taker.blockedOn == mv,
        "st=" + parkSt);
    check("w33j: taker upgraded to MVarPutResume.takeFrame via mvarTakeResumable",
        taker.next == MVarPutResume.takeFrame(), "next=" + taker.next);

    Fiber putter = mounted(sched, cap);
    boolean fast = Boolean.getBoolean("ghcjvm.allowUserFfi")
        || Boolean.getBoolean("ghcjvm.fastRuntime");
    if (fast) {
      // With inboxPending armed on mountedCap, tryPutSyncFast must miss!
      cap.inboxPending = true;
      check("w33j: mountedCap inboxPending causes tryPutSyncFast to miss",
          !mv.tryPutSyncFast(putter, "blocked-by-inbox"), "");
      cap.inboxPending = false;
      // With inboxPending clear, contended tryPutSyncFast hands off directly!
      check("w33j: contended tryPutSyncFast hands off to parked taker",
          mv.tryPutSyncFast(putter, "handoff-ok"), "");
      check("w33j: taker received handoff payload",
          "handoff-ok".equals(taker.readHandoffRef(0)), "r0=" + taker.readHandoffRef(0));
    } else {
      putter.r[1] = "handoff-ok";
      check("w33j: contended put hands off to parked taker", mv.put(putter) == Abi.CONTINUE, "");
      check("w33j: taker received handoff payload",
          "handoff-ok".equals(taker.readHandoffRef(0)), "r0=" + taker.readHandoffRef(0));
    }
  }

  private static void checkInvalidationFallback() {
    RtsSwitchPoints.resetForTests();
    try {
      Scheduler sched = new Scheduler(1);
      Capability cap = sched.caps.get(0);
      Fiber f = mounted(sched, cap);
      MVar mv = new MVar();
      check("w33j: pre-invalidation tryPutDirect succeeds", mv.tryPutDirect(f, "v1") == 1L, "");
      RtsSwitchPoints.invalidateSingleCapability();
      check("w33j: post-invalidation tryTake succeeds via CAS",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && "v1".equals(f.r[0]), "");
      f.r[1] = "v2";
      check("w33j: post-invalidation put succeeds via CAS", mv.put(f) == Abi.CONTINUE, "");
      check("w33j: post-invalidation take succeeds via CAS",
          mv.take(f) == Abi.CONTINUE && "v2".equals(f.r[0]), "");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }
}
