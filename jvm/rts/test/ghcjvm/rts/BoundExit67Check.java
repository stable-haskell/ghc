// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.locks.LockSupport;
/** BoundEntryOps exit-settlement triad (boundexit67): regression JavaFault/Error child faults the parent (never a clean resume into the unwritten ref); positive clean child (Haskell exceptions ride the IORef inside action_plus, so the Java child ends clean DONE) wakes the parent to read the ref; negative refusals spawn and park nothing. */
public final class BoundExit67Check {
  private BoundExit67Check() {}
  private static Scheduler s;
  private static int passed, failed;
  static final class Probe extends Code {
    static final int CLEAN = 0, FAULT = 1, ERROR = 2;
    final AtomicLong runs = new AtomicLong(), flagAtRun = new AtomicLong(-1L);
    final AtomicReference<String> carrierName = new AtomicReference<>();
    final AtomicLong refCell;
    final int mode;
    final Info info;
    Probe(AtomicLong refCell, int mode) {
      this.refCell = refCell; this.mode = mode;
      info = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<boundexit67>", 0, 1, 0, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      runs.incrementAndGet(); flagAtRun.set(f.osBound ? 1L : 0L);
      carrierName.set(Thread.currentThread().getName());
      if (mode == FAULT) return f.fault("boundchild67 fault boom");
      if (mode == ERROR) throw new AssertionError("boundchild67 error boom");
      refCell.set(42L);
      return Abi.DONE;
    }
    @Override public Info info(int label) { return info; }
  }
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.child-fault-faults-parent", BoundExit67Check::childFault);
      run("regression.child-error-faults-parent", BoundExit67Check::childError);
      run("positive.clean-child-wakes-parent", BoundExit67Check::cleanChild);
      run("negative.refusals-spawn-nothing", BoundExit67Check::negative);
    } finally { s.shutdown(); }
    System.out.println("boundexit67 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static boolean refuses(Runnable r) {
    try { r.run(); return false; } catch (RuntimeException e) { return true; }
  }
  private static Fiber parkable() {
    Fiber p = s.newFiber(0);
    p.next = ContinueResume.frame();
    return p;
  }
  private static int queueSize() {
    synchronized (RtsLock.LOCK) { return s.caps.get(0).runq.size(); }
  }
  private static void awaitRun(Probe probe) {
    long end = System.nanoTime() + 5_000_000_000L;
    while (probe.runs.get() == 0L && System.nanoTime() - end < 0L) LockSupport.parkNanos(1_000_000L);
    req(probe.runs.get() == 1L, "child did not run exactly once, runs=" + probe.runs.get());
  }
  private static void driveParentToDone(Fiber parent) {
    long end = System.nanoTime() + 5_000_000_000L;
    while (parent.state != FiberState.DONE && System.nanoTime() - end < 0L) {
      s.step();
      if (parent.state != FiberState.DONE) LockSupport.parkNanos(1_000_000L);
    }
    req(parent.state == FiberState.DONE, "parent never settled, state=" + parent.state
        + " fault=" + parent.faultMessage());
  }
  private static void childFault() {
    AtomicLong ref = new AtomicLong(-1L);
    Probe probe = new Probe(ref, Probe.FAULT);
    Fiber parent = parkable();
    req(BoundEntryOps.enter(parent, StablePtrOps.make(probe.info)) == Abi.BLOCK, "did not park");
    req(parent.state == FiberState.BLOCKED, "parent not parked");
    awaitRun(probe);
    req(parent.state == FiberState.BLOCKED, "parent resumed before owner wake-apply");
    driveParentToDone(parent);
    req(probe.runs.get() == 1L, "faulting action count " + probe.runs.get());
    req(ref.get() == -1L, "ref written by faulting child, ref=" + ref.get());
    req(parent.faultMessage() != null && parent.faultMessage().contains("fault boom"),
        "parent not faulted with child fault, fault=" + parent.faultMessage());
  }
  private static void childError() {
    AtomicLong ref = new AtomicLong(-1L);
    Probe probe = new Probe(ref, Probe.ERROR);
    Fiber parent = parkable();
    req(BoundEntryOps.enter(parent, StablePtrOps.make(probe.info)) == Abi.BLOCK, "did not park");
    awaitRun(probe);
    driveParentToDone(parent);
    req(probe.runs.get() == 1L, "erroring action count " + probe.runs.get());
    req(ref.get() == -1L, "ref written by erroring child, ref=" + ref.get());
    req(parent.faultMessage() != null && parent.faultMessage().contains("error boom"),
        "parent not faulted with child error, fault=" + parent.faultMessage());
  }
  private static void cleanChild() {
    AtomicLong ref = new AtomicLong(-1L);
    Probe probe = new Probe(ref, Probe.CLEAN);
    Fiber parent = parkable();
    req(BoundEntryOps.enter(parent, StablePtrOps.make(probe.info)) == Abi.BLOCK, "did not park");
    req(parent.state == FiberState.BLOCKED, "parent not parked");
    awaitRun(probe);
    req(parent.state == FiberState.BLOCKED, "parent resumed before owner wake-apply");
    req(ref.get() == 42L, "ref not initialized before parent resume, ref=" + ref.get());
    req(probe.flagAtRun.get() == 1L, "action did not run bound");
    req(probe.carrierName.get() != null
        && probe.carrierName.get().startsWith("ghcjvm-forkOS-"), "action off bound carrier");
    driveParentToDone(parent);
    req(probe.runs.get() == 1L, "action ran more than once");
    req(parent.faultMessage() == null, "clean child faulted the parent: " + parent.faultMessage());
    req(parent.blockedOn == null, "lane not cleared on wake-apply");
  }
  private static void negative() {
    Probe probe = new Probe(new AtomicLong(-1L), Probe.CLEAN);
    Object carrier = StablePtrOps.make(probe.info);
    Fiber ok = parkable();
    Fiber done = parkable(); done.state = FiberState.DONE;
    Fiber ready = parkable(); ready.state = FiberState.READY;
    Fiber bound = parkable(); bound.osBound = true;
    Fiber noResume = parkable(); noResume.next = null;
    Object freed = StablePtrOps.make(probe.info);
    StablePtrOps.free(freed);
    int before = queueSize();
    req(refuses(() -> BoundEntryOps.enter(null, carrier)), "null fiber accepted");
    req(refuses(() -> BoundEntryOps.enter(ok, null)), "null carrier accepted");
    req(refuses(() -> BoundEntryOps.enter(ok, new Object())), "non-carrier accepted");
    req(refuses(() -> BoundEntryOps.enter(ok, freed)), "freed carrier accepted");
    req(refuses(() -> BoundEntryOps.enter(done, carrier)), "DONE parent accepted");
    req(refuses(() -> BoundEntryOps.enter(ready, carrier)), "non-RUNNING parent accepted");
    req(refuses(() -> BoundEntryOps.enter(bound, carrier)), "already-bound parent accepted");
    req(refuses(() -> BoundEntryOps.enter(noResume, carrier)), "no-resume parent accepted");
    req(queueSize() == before, "refusals mutated runq");
    req(ok.state == FiberState.RUNNING && ok.blockedOn == null, "refusal parked the parent");
    req(probe.runs.get() == 0L, "refused leg ran the action");
  }
}
