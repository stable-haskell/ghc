// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
/** Bound-child throwTo triad (boundhard65): pending throwTo delivered by
 * the carrier at the BLOCK transition (regression: stranded carrier),
 * delivered at the active safe point (positive), held while masked and
 * delivered on unmask+signal (positive boundary); entry failure cancels
 * the claimed child and bad int-API inputs publish nothing (negative). */
public final class Boundhard65Check {
  private Boundhard65Check() {}
  private static Scheduler s;
  private static int passed, failed;
  static final class Probe extends Code {
    final AtomicLong runs = new AtomicLong();
    final CountDownLatch entered = new CountDownLatch(1);
    final CountDownLatch release = new CountDownLatch(1);
    final boolean latchYield;
    final Info info;
    Probe(boolean latchYield) {
      this.latchYield = latchYield;
      info = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<boundhard65>", 0, 1, 0, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      runs.incrementAndGet();
      if (latchYield) {
        entered.countDown();
        try { release.await(10L, TimeUnit.SECONDS); } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        return Abi.YIELD;
      }
      return Abi.DONE;
    }
    @Override public Info info(int label) { return info; }
  }
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.blocked-pending-delivered", Boundhard65Check::blockedPending);
      run("positive.active-safe-point-delivered", Boundhard65Check::activePending);
      run("positive.masked-boundary-held-then-delivered", Boundhard65Check::maskedBoundary);
      run("negative.entry-failure-and-int-refusals", Boundhard65Check::negative);
    } finally { s.shutdown(); }
    System.out.println("boundhard65 passed=" + passed + " failed=" + failed);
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
  private static void joinCarrier(Thread t) throws InterruptedException {
    t.join(10_000L); req(!t.isAlive(), "bound carrier stranded (did not terminate)");
  }
  private static HsException ex() { return new HsException(HsException.USER, "boundhard65"); }
  /** Park the child off-queue BLOCKED (as a BLOCK dispatch leaves it), still bound+registered. */
  private static ThreadOps.ForkOsThread blockedChild(Probe probe, int mask) {
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
    Fiber child = assoc.fiber();
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(child);
      child.state = FiberState.BLOCKED;
      child.blockedOn = null;
      child.waitToken = null;
      child.mask = mask;
    }
    return assoc;
  }
  private static void blockedPending() throws Throwable {
    Probe probe = new Probe(false);
    ThreadOps.ForkOsThread assoc = blockedChild(probe, Abi.UNMASKED);
    Fiber child = assoc.fiber();
    s.harnessOf(child).throwTo(child, ex(), "boundhard65-blocked");
    assoc.carrier().start();
    joinCarrier(assoc.carrier());
    req(child.state == FiberState.DONE, "blocked child not DONE: " + child.state);
    req(probe.runs.get() <= 1L, "child ran more than once: " + probe.runs.get());
    req(!queued(child), "finished child still queued");
  }
  private static void activePending() throws Throwable {
    Probe probe = new Probe(true);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
    Fiber child = assoc.fiber();
    assoc.carrier().start();
    req(probe.entered.await(10L, TimeUnit.SECONDS), "child never entered dispatch");
    // Enqueue pending while the carrier dispatch is live (marker held):
    // delivery must happen on the carrier at its yield safe point.
    s.harnessOf(child).throwTo(child, ex(), "boundhard65-active");
    probe.release.countDown();
    joinCarrier(assoc.carrier());
    req(child.state == FiberState.DONE, "active child not DONE: " + child.state);
    req(probe.runs.get() == 1L, "active child runs=" + probe.runs.get());
  }
  private static void maskedBoundary() throws Throwable {
    Probe probe = new Probe(false);
    ThreadOps.ForkOsThread assoc = blockedChild(probe, Abi.MASKED_UNINTERRUPTIBLE);
    Fiber child = assoc.fiber();
    s.harnessOf(child).throwTo(child, ex(), "boundhard65-masked");
    assoc.carrier().start();
    Thread.sleep(300L);
    req(assoc.carrier().isAlive(), "masked pending terminated carrier early");
    req(child.raised == null, "masked pending delivered early");
    req(probe.runs.get() == 0L, "masked child ran before unmask");
    child.mask = Abi.UNMASKED;
    assoc.task().signalCarrier();
    joinCarrier(assoc.carrier());
    req(child.state == FiberState.DONE, "unmasked child not DONE: " + child.state);
    req(probe.runs.get() <= 1L, "unmasked child runs=" + probe.runs.get());
  }
  private static void negative() throws Throwable {
    Probe probe = new Probe(false);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info, null);
    Fiber child = assoc.fiber();
    child.state = FiberState.DONE; // carrier entry must refuse on a DONE child
    assoc.carrier().start();
    joinCarrier(assoc.carrier());
    req(probe.runs.get() == 0L, "entry-failed child ran");
    req(assoc.task().boundFiber() == null, "entry failure left claimed child attached");
    req(!queued(child), "entry failure left child queued");
    req(!child.osBound, "entry failure left child bound");
    Fiber parent = blockedParent();
    int before;
    synchronized (RtsLock.LOCK) { before = s.caps.get(0).runq.size(); }
    req(ThreadOps.forkOSCreateThread(parent, new Object()) != 0, "non-carrier accepted");
    req(ThreadOps.forkOSCreateThread(parent, null) != 0, "null carrier accepted");
    synchronized (RtsLock.LOCK) {
      req(s.caps.get(0).runq.size() == before, "refused int fork mutated runq");
    }
  }
}
