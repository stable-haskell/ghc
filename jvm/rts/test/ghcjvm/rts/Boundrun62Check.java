// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
/** Bound-carrier loop + forkOSCreateThread int triad (boundrun62):
 * regression loop runs child once; positive stable-ptr int, migrate
 * refusal, claim-once; negative bad carriers/parents publish nothing. */
public final class Boundrun62Check {
  private Boundrun62Check() {}
  private static Scheduler s;
  private static int passed, failed;
  static final class Probe extends Code {
    final AtomicLong runs = new AtomicLong(), flagAtRun = new AtomicLong(-1L);
    final AtomicReference<String> carrierName = new AtomicReference<>();
    final AtomicReference<Fiber> fiberAtRun = new AtomicReference<>();
    final Info info;
    Probe() { info = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<boundrun62>", 0, 1, 0, 0, 0); }
    @Override public int run(int label, Fiber f) {
      runs.incrementAndGet(); flagAtRun.set(f.osBound ? 1L : 0L);
      carrierName.set(Thread.currentThread().getName()); fiberAtRun.set(f);
      return Abi.DONE;
    }
    @Override public Info info(int label) { return info; }
  }
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.busy-capability", Boundrun62Check::busy);
      run("regression.loop-runs-child-once", Boundrun62Check::regressionLoop);
      run("positive.stable-ptr-int-runs-once", Boundrun62Check::positiveInt);
      run("positive.migrate-refused-claim-once", Boundrun62Check::positiveRefusals);
      run("negative.int-and-entry-refusals", Boundrun62Check::negative);
    } finally { s.shutdown(); }
    System.out.println("boundrun62 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber blockedParent() { Fiber p = s.newFiber(0); s.block(p); return p; }
  private static boolean queued(Fiber f) {
    synchronized (RtsLock.LOCK) { return s.caps.get(0).runq.contains(f); }
  }
  private static int queueSize() {
    synchronized (RtsLock.LOCK) { return s.caps.get(0).runq.size(); }
  }
  private static void joinCarrier(Thread t) throws InterruptedException {
    t.join(10_000L); req(!t.isAlive(), "bound carrier did not terminate");
  }
  private static boolean refuses(Runnable r) {
    try { r.run(); return false; } catch (RuntimeException e) { return true; }
  }
  private static void busy() throws Throwable {
    Probe probe = new Probe();
    Fiber parent = blockedParent();
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(parent, probe.info);
    Capability cap = s.caps.get(0);
    synchronized (RtsLock.LOCK) { cap.dispatchingFiber = parent; }
    try {
      Thread carrier = assoc.carrier();
      carrier.start();
      long end = System.nanoTime() + 5_000_000_000L;
      while (carrier.getState() != Thread.State.WAITING && System.nanoTime() < end)
        java.util.concurrent.locks.LockSupport.parkNanos(1_000_000L);
      req(carrier.getState() == Thread.State.WAITING, "carrier did not park");
      req(queued(assoc.fiber()), "busy capability lost queued child");
      req(probe.runs.get() == 0, "ran on occupied capability");
    } finally {
      synchronized (RtsLock.LOCK) { cap.dispatchingFiber = null; assoc.task().signalCarrier(); }
    }
    joinCarrier(assoc.carrier());
    req(probe.runs.get() == 1 && assoc.fiber().state == FiberState.DONE, "lost or repeated child");
  }
  private static void regressionLoop() throws Throwable {
    Probe probe = new Probe();
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
    Fiber child = assoc.fiber();
    req(child.osBound && queued(child), "child not published bound+queued");
    req(s.takeNext(s.caps.get(0)) == null, "main carrier took bound child");
    req(probe.runs.get() == 0L, "action ran before carrier start");
    assoc.carrier().start(); joinCarrier(assoc.carrier());
    req(probe.runs.get() == 1L, "action run count " + probe.runs.get());
    req(probe.flagAtRun.get() == 1L, "action observed unbound fiber");
    req(probe.carrierName.get() != null
        && probe.carrierName.get().startsWith("ghcjvm-forkOS-"), "action off named carrier");
    req(child.state == FiberState.DONE, "child not DONE after loop");
    req(!child.osBound && assoc.task().boundFiber() == null, "exit did not detach");
    req(refuses(() -> assoc.carrier().start()), "carrier double-start accepted");
    req(probe.runs.get() == 1L, "action ran twice");
  }
  private static void positiveInt() throws Throwable {
    Probe probe = new Probe();
    int rc = ThreadOps.forkOSCreateThread(blockedParent(), StablePtrOps.make(probe.info));
    req(rc == 0, "forkOSCreateThread rc=" + rc);
    long deadline = System.currentTimeMillis() + 10_000L;
    while (System.currentTimeMillis() < deadline) {
      Fiber f = probe.fiberAtRun.get();
      if (f != null && f.state == FiberState.DONE) break;
      Thread.sleep(5L);
    }
    Fiber child = probe.fiberAtRun.get();
    req(probe.runs.get() == 1L, "stable-ptr action run count " + probe.runs.get());
    req(child != null && child.state == FiberState.DONE, "stable-ptr child not DONE");
    req(probe.flagAtRun.get() == 1L, "stable-ptr action observed unbound fiber");
  }
  private static void positiveRefusals() throws Throwable {
    Probe probe = new Probe();
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
    Fiber child = assoc.fiber();
    s.migrate(child, 0);
    req(child.capId == 0 && queued(child) && child.osBound, "bound migration mutated fiber");
    assoc.carrier().start(); joinCarrier(assoc.carrier());
    req(child.state == FiberState.DONE && probe.runs.get() == 1L, "child stranded after migrate refusal");
    Probe probe2 = new Probe();
    AtomicReference<ThreadOps.ForkOsThread> self = new AtomicReference<>();
    AtomicLong secondRefused = new AtomicLong(-1L);
    ThreadOps.ForkOsThread assoc2 = ThreadOps.forkOS_createThread(blockedParent(), probe2.info, () -> {
      ThreadOps.ForkOsThread a = self.get();
      req(Dispatcher.runBoundCarrier(a.fiber(), a.task()) == Abi.DONE, "loop status not DONE");
      secondRefused.set(refuses(() -> Dispatcher.runBoundCarrier(a.fiber(), a.task())) ? 1L : 0L);
    });
    self.set(assoc2); assoc2.carrier().start(); joinCarrier(assoc2.carrier());
    req(secondRefused.get() == 1L, "second loop entry accepted");
    req(probe2.runs.get() == 1L, "claimed-twice action ran " + probe2.runs.get() + " times");
  }
  private static void negative() {
    Probe probe = new Probe();
    Fiber parent = blockedParent();
    Fiber done = s.newFiber(0); s.block(done); done.state = FiberState.DONE;
    Object carrier = StablePtrOps.make(probe.info);
    int before = queueSize();
    req(ThreadOps.forkOSCreateThread(parent, null) != 0, "null carrier accepted");
    req(ThreadOps.forkOSCreateThread(parent, new Object()) != 0, "non-carrier accepted");
    req(ThreadOps.forkOSCreateThread(done, carrier) != 0, "DONE parent accepted");
    req(ThreadOps.forkOSCreateThread(null, carrier) != 0, "null parent accepted");
    req(queueSize() == before, "refused int fork mutated runq");
    req(refuses(() -> Dispatcher.runBoundCarrier(parent, new BoundTask())), "unbound loop entry accepted");
    req(refuses(() -> Dispatcher.runBoundCarrier(null, null)), "null loop entry accepted");
    req(probe.runs.get() == 0L, "refused leg ran the action");
  }
}
