// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.Map;

/**
 * Focused check for {@link WeakSnapshotTaker} (Goal 0024 weak
 * family): assembly from live scheduler state plus the fail-closed
 * no-program rule. Per-fiber capture and the pass itself stay owned
 * by {@code RootSnapshot}/{@code WeakTrace} checks.
 */
public final class WeakSnapshotTakerCheck {
  private static int failures;

  private static void check(String name, boolean condition, String detail) {
    if (condition) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during taker check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  public static void main(String[] args) throws Exception {
    assembly();
    noProgramAborts();
    if (failures != 0) {
      System.out.println("weak-taker-cases FAILED: " + failures);
      System.exit(1);
    }
    System.out.println("weak-taker-cases PASS");
  }

  private static void assembly() throws Exception {
    Scheduler s = new Scheduler(1);
    s.attachProgram(new Linker(Map.of()));
    Info entry = Info.block(new NeverCode(), 0, Abi.FUNCTION, "taker-root", 0, 0, 0, 0);
    Fiber f = s.newRoot(0, 1000, 64, false, entry, false);
    Object key = new Object();
    // W14-2: scheduler-spawned fibers start unmounted (zero scratch
    // bytes); stage through the parked handoff slot. The snapshot below
    // still asserts rRegs[0] == key (assertion unchanged).
    f.writeHandoffRef0(key);
    HsException pe = new HsException("pend", new Object());
    f.enqueueAsync(new AsyncReq(9L, pe, "test"));
    Object kept = new Object();
    StableTable.StablePtr sp = StableTable.RUNTIME.mkPtr(kept);
    Object cell = new Object();
    CafRegistry.RUNTIME.putIfAbsent("taker-caf", cell);
    try {
      RootSnapshot snap = WeakSnapshotTaker.take(s);
      check("taker.fibers", snap.fibers().size() == 1 && snap.fibers().get(0).rRegs[0] == key,
          "fibers=" + snap.fibers().size());
      check("taker.pending", snap.fibers().get(0).pendingAsyncExceptions.size() == 1
          && snap.fibers().get(0).pendingAsyncExceptions.get(0) == pe
          && snap.fibers().get(0).pendingAsyncCount == 1, "pending");
      check("taker.stable",
          snap.stablePtrs().size() == 1 && snap.stablePtrs().get(0).referent == kept, "stable");
      check("taker.cafs", snap.cafs().size() == 1 && snap.cafs().get(0) == cell, "cafs");
      check("taker.empty-lists", snap.statics().isEmpty() && snap.rtsRoots().isEmpty()
          && snap.inboxExceptions().isEmpty() && snap.inboxLiveFibers().isEmpty()
          && snap.handoffs().isEmpty() && snap.threadIdLiveFibers().isEmpty()
          && snap.nativeFrames().isEmpty() && snap.sparks().isEmpty(), "empties");
    } finally {
      StableTable.RUNTIME.free(sp.id);
      CafRegistry.RUNTIME.resetForTest();
    }
  }

  private static void noProgramAborts() throws Exception {
    Scheduler s = new Scheduler(1);
    Info entry = Info.block(new NeverCode(), 0, Abi.FUNCTION, "taker-noprog", 0, 0, 0, 0);
    s.newRoot(0, 1000, 64, false, entry, false);
    boolean aborted = false;
    String msg = "";
    try {
      WeakSnapshotTaker.take(s);
    } catch (RootSnapshot.SnapshotFailedException e) {
      aborted = true;
      msg = e.getMessage();
    }
    check("taker.no-program-aborts", aborted && msg.contains("no program attached"), msg);
  }
}
