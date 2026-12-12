// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.List;
/** A pending clone retains its parked requester and reply after StablePtr release. */
public final class CloneRootCheck {
  private CloneRootCheck() {}
  private static int failures;
  private static final Info SNAPSHOT_INFO = Info.constructor(
      "ghc-internal:GHC.Internal.Stack.CloneStack.StackSnapshot", 1, new byte[] {Abi.REP_REF});
  private static final Info BOX_INFO =
      Info.constructor("CloneRoot.Box", 1, new byte[] {Abi.REP_REF});
  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) failures++;
  }
  private static Con box(Object payload) { return new Con.R1(BOX_INFO, payload); }
  private static final class FailCode extends Code {
    @Override public int run(int label, Fiber f) { return f.fault("entered in clone-root check"); }
    @Override public Info info(int label) { return null; }
  }
  private static Pap act() {
    return Pap.ofFunction(Info.blockWithFormal(
        new FailCode(), 0, Abi.FUNCTION, "clone-root-act", 0, 0, 1, 0, 0));
  }
  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }
  private static Fiber parkOn(MVar gate) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = gate.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }
  private static boolean derefReturns(Weak w, Object val) {
    Fiber probe = fresh();
    return w.stateAcquire() == Weak.LIVE && Weak.deRef(probe, w) == Abi.RETURN
        && probe.w[0] == 1 && probe.r[0] == val;
  }
  private static void freedPtrReplySurvives() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Fiber target = parkOn(new MVar());
      MVar reply = new MVar();
      Object val = box("clone-val");
      Weak.mk(mut, reply, val, act());
      Weak w = (Weak) mut.r[0];
      Object carrier = StablePtrOps.make(reply);
      Fiber requester = parkOn(reply);
      StackClone.CloneRequest req = new StackClone.CloneRequest(reply, SNAPSHOT_INFO, requester);
      StablePtrOps.free(carrier);
      boolean stale = false;
      try { StablePtrOps.deRef(carrier); } catch (IllegalStateException e) {
        stale = e.getMessage() != null && e.getMessage().contains("stale StablePtr");
      }
      check("cloneroot: freed ptr deref refuses", stale, "no stale refusal");
      check("cloneroot: freed ptr leaves live table",
          StableTable.RUNTIME.livePtrs().stream().noneMatch(sp -> sp.referent == reply), "live");
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(target).addFiber(requester)
          .stablePtrs(StableTable.RUNTIME.livePtrs())
          .inbox(List.of(new MessageWakeup(target, req))).build();
      check("cloneroot: parked requester retained", snap.inboxLiveFibers().contains(1),
          "inboxLive=" + snap.inboxLiveFibers());
      check("cloneroot: reply is sole rts root",
          snap.rtsRoots().stream().anyMatch(o -> o == reply)
              && snap.stablePtrs().stream().noneMatch(sp -> sp.referent == reply),
          "rtsRoots=" + snap.rtsRoots());
      check("cloneroot: wakeup marks target inbox-live",
          snap.inboxLiveFibers().contains(0), "inboxLive=" + snap.inboxLiveFibers());
      WeakTrace.PassResult r = WeakTrace.runPass(target, snap);
      check("cloneroot: no deaths in flight", !r.aborted && r.deaths == 0,
          "aborted=" + r.aborted + " deaths=" + r.deaths);
      check("cloneroot: reply-keyed weak live", derefReturns(w, val), "state=" + w.stateAcquire());
    } finally { Weak.resetForTest(); }
  }
  private static void wakeupRetainsTarget() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Fiber target = parkOn(new MVar());
      Object key = box("target-key");
      Object val = box("target-val");
      if (!target.reserve(0, 1)) throw new AssertionError("stack setup");
      target.pushR(key);
      Weak.mk(mut, key, val, act());
      Weak w = (Weak) mut.r[0];
      StackClone.CloneRequest req = new StackClone.CloneRequest(new MVar(), SNAPSHOT_INFO);
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(target)
          .inbox(List.of(new MessageWakeup(target, req))).build();
      WeakTrace.PassResult r = WeakTrace.runPass(target, snap);
      boolean[] flags = r.censusRetainedCopy();
      check("cloneroot: target census-retained",
          !r.aborted && flags != null && flags.length == 1 && flags[0],
          "flags=" + java.util.Arrays.toString(flags));
      check("cloneroot: target stack key live", r.deaths == 0 && derefReturns(w, val),
          "deaths=" + r.deaths + " state=" + w.stateAcquire());
    } finally { Weak.resetForTest(); }
  }
  private static void ordinaryWakeupRootsNothing() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Fiber target = parkOn(new MVar());
      MVar reply = new MVar();
      Weak.mk(mut, reply, box("plain-val"), act());
      Weak w = (Weak) mut.r[0];
      StablePtrOps.free(StablePtrOps.make(reply));
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(target)
          .stablePtrs(StableTable.RUNTIME.livePtrs())
          .inbox(List.of(new MessageWakeup(target, new Object()))).build();
      check("cloneroot: ordinary wakeup supplies no rts root",
          snap.rtsRoots().stream().noneMatch(o -> o == reply), "rtsRoots=" + snap.rtsRoots());
      WeakTrace.PassResult r = WeakTrace.runPass(target, snap);
      Fiber probe = fresh();
      check("cloneroot: reply weak dies without clone request",
          !r.aborted && r.deaths == 1 && w.stateAcquire() != Weak.LIVE
              && Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 0,
          "deaths=" + r.deaths + " state=" + w.stateAcquire());
    } finally { Weak.resetForTest(); }
  }
  private static void uncapturedTargetRefuses() throws Exception {
    Fiber parked = parkOn(new MVar());
    StackClone.CloneRequest req = new StackClone.CloneRequest(new MVar(), SNAPSHOT_INFO);
    boolean refused = false;
    String msg = "";
    try {
      new RootSnapshot.Builder().addFiber(parked)
          .inbox(List.of(new MessageWakeup(fresh(), req))).build();
    } catch (RootSnapshot.SnapshotFailedException e) { refused = true; msg = e.getMessage(); }
    check("cloneroot: uncaptured wakeup target refuses",
        refused && msg.contains("wakeup target was not captured"), msg);
  }
  public static void main(String[] args) throws Exception {
    freedPtrReplySurvives();
    wakeupRetainsTarget();
    ordinaryWakeupRootsNothing();
    uncapturedTargetRefuses();
    if (failures != 0) {
      System.out.println("clone-root-cases FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("clone-root-cases ok");
  }
}
