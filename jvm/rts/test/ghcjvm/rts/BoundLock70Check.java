// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.LockSupport;
/** Boundary-permit triad (boundlock70): regression -- permit held across snapshot-to-publish excludes bound dispatch, and shutdown timeout must not sweep a running bound child; positive -- release admits bound dispatch and the owner pass; negative -- non-owner/re-entrant permit refusal, idle census refuses under a live marker without raising waiters. */
public final class BoundLock70Check {
  private BoundLock70Check() {}
  private static Scheduler s;
  private static int passed, failed;
  static final class Probe extends Code {
    final AtomicLong runs = new AtomicLong();
    final CountDownLatch entered = new CountDownLatch(1), release = new CountDownLatch(1);
    final boolean wedge;
    final Info info, retInfo;
    Probe(boolean wedge) {
      this.wedge = wedge;
      info = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<boundlock70>", 0, 1, 0, 0, 0);
      retInfo = Info.blockWithFormal(this, 0, Abi.RETURN_POINT, "<boundlock70-ret>", 0, 1, 0, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      long n = runs.incrementAndGet();
      entered.countDown();
      if (wedge && n == 1L) {
        try { release.await(); } catch (InterruptedException e) { Thread.currentThread().interrupt(); }
      }
      if (n == 1L) { f.next = retInfo; f.state = FiberState.BLOCKED; return Abi.BLOCK; }
      return Abi.DONE;
    }
    @Override public Info info(int label) { return info; }
  }
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    try {
      run("regression.permit-excludes-bound-dispatch", BoundLock70Check::permitExcludes);
      run("positive.release-admits-owner-pass", BoundLock70Check::releaseAdmitsPass);
      run("negative.nonowner-and-reentrant-refuse", BoundLock70Check::refusals);
      run("negative.idle-refuses-under-marker", BoundLock70Check::idleRefuses);
      run("regression.shutdown-no-sweep-while-wedged", BoundLock70Check::shutdownNoSweep);
    } finally { System.out.println("boundlock70 passed=" + passed + " failed=" + failed); }
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber blockedParent() { Fiber p = s.newFiber(0); p.next = ContinueResume.frame(); s.block(p); return p; }
  private static void awaitWaiting(Thread t, String w) {
    long end = System.nanoTime() + 10_000_000_000L;
    while (t.getState() != Thread.State.WAITING && System.nanoTime() < end) LockSupport.parkNanos(1_000_000L);
    req(t.getState() == Thread.State.WAITING, w + " state=" + t.getState());
  }
  private static void joinDead(Thread t, String w) throws Throwable {
    t.join(10_000L); req(!t.isAlive(), w);
  }
  private static Scheduler fresh() throws Linker.Refused, Json.Refused { s = new Scheduler(1); s.attachProgram(new Linker(java.util.Map.of())); s.bindCarrier(0); return s; }
  private static void permitExcludes() throws Throwable {
    fresh();
    try {
      Probe probe = new Probe(false);
      ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
      Fiber child = assoc.fiber();
      assoc.carrier().start();
      req(probe.entered.await(10L, TimeUnit.SECONDS), "bound child never dispatched");
      awaitWaiting(assoc.carrier(), "carrier never parked after BLOCK");
      req(probe.runs.get() == 1L, "bound child runs=" + probe.runs.get());
      synchronized (RtsLock.LOCK) {
        child.state = FiberState.READY;
        if (!s.caps.get(0).runq.contains(child)) { s.caps.get(0).runq.addLast(child); child.runQueueCap = 0; }
      }
      req(s.tryAcquireBoundaryPermit(), "owner permit refused with clear marker");
      try {
        assoc.task().signalCarrier();
        Thread.sleep(300L);
        req(probe.runs.get() == 1L, "bound dispatch ran under live permit (TOCTOU), runs=" + probe.runs.get());
      } finally { s.releaseBoundaryPermit(); }
      joinDead(assoc.carrier(), "bound carrier stranded after permit release");
      req(child.state == FiberState.DONE && probe.runs.get() == 2L,
          "bound child after release state=" + child.state + " runs=" + probe.runs.get());
    } finally { s.shutdown(); s.unbindCarrier(0); }
  }
  private static void releaseAdmitsPass() throws Throwable {
    fresh();
    try {
      Weak.resetForTest();
      Weak.requestPass();
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      req(s.tryAcquireBoundaryPermit(), "owner permit refused");
      s.releaseBoundaryPermit();
      var result = s.serviceYieldBoundaryPass(s.caps.get(0), f);
      req(result != null && result.published() && !Weak.isPendingPass(),
          "owner boundary after release did not service " + (result == null ? "skipped" : result.reason));
      synchronized (RtsLock.LOCK) { s.caps.get(0).runq.remove(f); f.runQueueCap = -1; }
    } finally { s.shutdown(); s.unbindCarrier(0); }
  }
  private static void refusals() throws Throwable {
    fresh();
    try {
      AtomicBoolean foreign = new AtomicBoolean(true);
      Thread t = new Thread(() -> foreign.set(s.tryAcquireBoundaryPermit()));
      t.start();
      t.join(10_000L);
      req(!t.isAlive() && !foreign.get(), "non-owner thread acquired the permit");
      req(s.tryAcquireBoundaryPermit(), "owner permit refused");
      try {
        req(!s.tryAcquireBoundaryPermit(), "holder re-acquired permit re-entrantly");
      } finally { s.releaseBoundaryPermit(); }
      req(s.tryAcquireBoundaryPermit(), "permit not re-acquirable after release");
      s.releaseBoundaryPermit();
    } finally { s.shutdown(); s.unbindCarrier(0); }
  }
  private static void idleRefuses() throws Throwable {
    fresh();
    try {
      Fiber root = s.newFiber(0);
      root.next = ContinueResume.frame(); root.state = FiberState.BLOCKED; root.blockedOn = new MVar();
      Fiber marker = s.newFiber(0);
      synchronized (RtsLock.LOCK) { s.caps.get(0).dispatchingFiber = marker; }
      try {
        req(!s.serviceIdleAllowUserFfi(root), "idle census ran under a live dispatch marker");
        req(root.raised == null, "idle walk raised a waiter under a live marker");
      } finally {
        synchronized (RtsLock.LOCK) { s.caps.get(0).dispatchingFiber = null; }
      }
    } finally { s.shutdown(); s.unbindCarrier(0); }
  }
  private static void shutdownNoSweep() throws Throwable {
    fresh();
    Probe probe = new Probe(true);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
    Fiber child = assoc.fiber();
    assoc.carrier().start();
    req(probe.entered.await(10L, TimeUnit.SECONDS), "wedged bound child never entered");
    s.shutdown();
    req(child.state != FiberState.DONE, "shutdown swept a running bound child to DONE");
    req(assoc.carrier().isAlive(), "wedged carrier force-stopped by shutdown");
    req(!s.shutdownBoundQuiesced(), "wedged shutdown claimed quiesced");
    req(s.shutdownLiveBoundCarriers().contains(assoc.carrier().getName()),
        "wedged carrier not named: " + s.shutdownLiveBoundCarriers());
    probe.release.countDown();
    joinDead(assoc.carrier(), "released wedged carrier stranded");
    s.unbindCarrier(0);
  }
}
