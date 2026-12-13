// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.atomic.AtomicReference;
/** Bound-carrier GC/fault triad (boundgc67): regression -- bound BLOCK
 * preserves the owed pass for the cap-0 owner, bound STM Runtime escape
 * publishes FAULT/DONE; positive -- owner YIELD services the preserved
 * pass; negative -- non-owner/live-marker refuse, half-armed STM closed. */
public final class BoundGc67Check {
  private BoundGc67Check() {}
  private static Scheduler s;
  private static int passed, failed;
  static final class Probe extends Code {
    // The carrier is the sole writer. A Code object may capture only safe leaves.
    volatile long runs;
    final int first;
    Probe(int first) { this.first = first; }
    @Override public int run(int label, Fiber f) {
      if (++runs == 1L && first != Abi.DONE) {
        f.next = Info.blockWithFormal(this, 0, Abi.RETURN_POINT, "<boundgc67-ret>", 0, 1, 0, 0, 0);
        if (first == Abi.BLOCK) f.state = FiberState.BLOCKED;
        return first;
      }
      return Abi.DONE;
    }
    @Override public Info info(int label) {
      return Info.blockWithFormal(this, label, Abi.FUNCTION, "<boundgc67>", 0, 1, 0, 0, 0);
    }
  }
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1); s.attachProgram(new Linker(java.util.Map.of())); s.bindCarrier(0);
    try {
      run("regression.bound-block-preserves-pass", BoundGc67Check::boundBlockPreserves);
      run("positive.owner-yield-services-preserved", BoundGc67Check::ownerYieldServices);
      run("regression.bound-runtime-publishes-fault", BoundGc67Check::boundRuntimeFault);
      run("negative.nonowner-and-marker-refuse", BoundGc67Check::guardRefusals);
      run("negative.half-armed-stm-fails-closed", BoundGc67Check::halfArmedStm);
    } finally { s.shutdown(); s.unbindCarrier(0); }
    System.out.println("boundgc67 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber blockedParent() { Fiber p = s.newFiber(0); p.next = ContinueResume.frame(); s.block(p); return p; }
  private static boolean queued(Fiber f) {
    synchronized (RtsLock.LOCK) { return s.caps.get(0).runq.contains(f); }
  }
  private static void joinCarrier(Thread t) throws InterruptedException {
    t.join(10_000L); req(!t.isAlive(), "bound carrier stranded (did not terminate)");
  }
  private static void boundBlockPreserves() throws Throwable {
    Weak.resetForTest();
    Weak.requestPass();
    Probe probe = new Probe(Abi.BLOCK);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info(0));
    Fiber child = assoc.fiber();
    assoc.carrier().start();
    long end = System.nanoTime() + 10_000_000_000L;
    while (assoc.carrier().getState() != Thread.State.WAITING && System.nanoTime() < end)
      java.util.concurrent.locks.LockSupport.parkNanos(1_000_000L);
    req(assoc.carrier().getState() == Thread.State.WAITING, "carrier never parked after BLOCK");
    req(probe.runs == 1L, "bound BLOCK child runs=" + probe.runs);
    req(Weak.isPendingPass(), "bound boundary consumed the owed pass (concurrent census)");
    synchronized (RtsLock.LOCK) {
      child.state = FiberState.READY;
      if (!s.caps.get(0).runq.contains(child)) {
        s.caps.get(0).runq.addLast(child);
        child.runQueueCap = 0;
      }
    }
    assoc.task().signalCarrier();
    joinCarrier(assoc.carrier());
    req(child.state == FiberState.DONE && probe.runs == 2L,
        "released bound child state=" + child.state + " runs=" + probe.runs);
    req(Weak.isPendingPass(), "owed pass lost across bound completion");
  }
  private static void ownerYieldServices() throws Throwable {
    Probe probe = new Probe(Abi.YIELD);
    Fiber p = s.newFiber(0);
    p.next = probe.info(0);
    req(s.stepCapability(0), "owner step made no progress");
    req(probe.runs == 1L, "owner probe runs=" + probe.runs);
    req(!Weak.isPendingPass(), "owner YIELD boundary did not service preserved pass");
    req(s.stepCapability(0), "owner resume step made no progress");
    req(p.state == FiberState.DONE && probe.runs == 2L,
        "owner probe state=" + p.state + " runs=" + probe.runs);
  }
  private static void boundRuntimeFault() throws Throwable {
    Probe probe = new Probe(Abi.DONE);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info(0));
    Fiber child = assoc.fiber();
    synchronized (RtsLock.LOCK) {
      child.stmResumeBody = () -> { throw new IllegalStateException("boundgc67-stm-fault"); };
      child.stmResumeTrace = new java.util.ArrayList<>();
    }
    assoc.carrier().start();
    joinCarrier(assoc.carrier());
    req(child.state == FiberState.DONE, "faulted bound child not DONE: " + child.state);
    req(child.faultMessage() != null && child.faultMessage().contains("boundgc67-stm-fault"),
        "fault not recorded: " + child.faultMessage());
    req(probe.runs == 0L, "faulted child body ran");
    synchronized (RtsLock.LOCK) {
      req(s.caps.get(0).dispatchingFiber == null, "dispatch marker stranded after fault"); }
    req(!queued(child), "faulted child still queued");
  }
  private static void guardRefusals() throws Throwable {
    Weak.resetForTest();
    Weak.requestPass();
    Probe probe = new Probe(Abi.DONE);
    Fiber f = s.newFiber(0);
    f.next = Info.blockWithFormal(probe, 0, Abi.RETURN_POINT, "<boundgc67-ret>", 0, 1, 0, 0, 0);
    AtomicReference<Object> foreign = new AtomicReference<>(new Object());
    Thread t = new Thread(() -> foreign.set(s.serviceYieldBoundaryPass(s.caps.get(0), f)));
    t.start();
    t.join(10_000L);
    req(!t.isAlive() && foreign.get() == null && Weak.isPendingPass(),
        "non-owner thread serviced the pass");
    synchronized (RtsLock.LOCK) { s.caps.get(0).dispatchingFiber = f; }
    try {
      req(s.serviceYieldBoundaryPass(s.caps.get(0), f) == null && Weak.isPendingPass(),
          "owner serviced under a live dispatch marker");
    } finally {
      synchronized (RtsLock.LOCK) { s.caps.get(0).dispatchingFiber = null; }
    }
    var result = s.serviceYieldBoundaryPass(s.caps.get(0), f);
    req(result != null && result.published() && !Weak.isPendingPass(),
        "owner boundary with clear marker did not service " + (result == null ? "skipped" : result.reason));
    synchronized (RtsLock.LOCK) { s.caps.get(0).runq.remove(f); f.runQueueCap = -1; }
  }
  private static void halfArmedStm() throws Throwable {
    Probe probe = new Probe(Abi.DONE);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info(0));
    Fiber child = assoc.fiber();
    synchronized (RtsLock.LOCK) {
      child.stmResumeBody = () -> StmTxn.Outcome.COMMITTED;
      child.stmResumeTrace = null;
    }
    assoc.carrier().start();
    joinCarrier(assoc.carrier());
    req(child.state == FiberState.DONE && probe.runs == 1L,
        "half-armed child state=" + child.state + " runs=" + probe.runs);
    req(child.faultMessage() == null, "half-armed resume faulted: " + child.faultMessage());
  }
}
