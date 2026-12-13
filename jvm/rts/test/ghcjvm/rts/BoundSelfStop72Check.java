// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.LockSupport;
/** Self-dispatch quiescence guard + refused-shutdown gating (selfstop72,
 * gcgate71 issues 2-3): regression -- lone bound carrier mid-dispatch
 * quiescing itself refuses (was bypassed by the empty-live fast path);
 * positive -- carrier-free quiesce succeeds and the quiesced shutdown
 * sweep runs; negative -- wedged carrier times out bounded and named,
 * never swept or force-stopped, retires on {@code stopped} after release. */
public final class BoundSelfStop72Check {
  private BoundSelfStop72Check() {}
  private static Scheduler s;
  private static int passed, failed;
  private static final Object ACTION = new Object();
  static final class Probe extends Code {
    // The carrier is the sole writer. A Code object may capture only safe leaves.
    final int mode;
    volatile long runs;
    volatile boolean attempted, quiesceResult;
    volatile long quiesceMs = -1L;
    Probe(int mode) { this.mode = mode; }
    @Override public int run(int label, Fiber f) {
      long n = ++runs;
      if (mode == 1 && n == 1L) {
        long t0 = System.nanoTime();
        quiesceResult = s.quiesceBoundCarriers(10_000_000_000L);
        quiesceMs = (System.nanoTime() - t0) / 1_000_000L;
        attempted = true;
        f.next = Info.blockWithFormal(this, 0, Abi.RETURN_POINT, "<boundselfstop72-ret>", 0, 1, 0, 0, 0);
        f.state = FiberState.BLOCKED;
        return Abi.BLOCK;
      }
      return Abi.DONE;
    }
    @Override public Info info(int label) {
      return Info.blockWithFormal(this, label, Abi.FUNCTION, "<boundselfstop72>", 0, 1, 0, 0, 0);
    }
  }
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    run("regression.self-dispatch-alone-refuses", BoundSelfStop72Check::selfDispatchAlone);
    run("positive.carrier-free-quiesces-and-sweeps", BoundSelfStop72Check::carrierFree);
    run("negative.wedged-timeout-no-teardown", BoundSelfStop72Check::wedgedTimeout);
    System.out.println("boundselfstop72 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber blockedParent() { Fiber p = s.newFiber(0); s.block(p); return p; }
  private static void awaitLatch(CountDownLatch l, String w) throws Throwable {
    req(l.await(10L, TimeUnit.SECONDS), w);
  }
  private static void awaitWaiting(Thread t, String w) {
    long end = System.nanoTime() + 10_000_000_000L;
    while (t.getState() != Thread.State.WAITING && System.nanoTime() - end < 0L) LockSupport.parkNanos(1_000_000L);
    req(t.getState() == Thread.State.WAITING, w + " state=" + t.getState());
  }
  private static void joinDead(Thread t, String w) throws Throwable {
    t.join(10_000L); req(!t.isAlive(), w);
  }
  private static void selfDispatchAlone() throws Throwable {
    s = new Scheduler(1);
    Probe probe = new Probe(1);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info(0));
    Fiber child = assoc.fiber();
    assoc.carrier().start();
    awaitWaiting(assoc.carrier(), "lone carrier never parked after BLOCK");
    req(probe.attempted && probe.runs == 1L, "self-quiesce never ran mid-dispatch");
    req(!probe.quiesceResult, "lone self-dispatch quiesced (guard bypass)");
    req(probe.quiesceMs >= 0L && probe.quiesceMs < 5_000L, "self-dispatch refusal blocked, ms=" + probe.quiesceMs);
    req(!s.shutdownBoundQuiesced(), "self-dispatch refusal recorded quiesced");
    req(s.shutdownLiveBoundCarriers().isEmpty(), "self named as live non-self carrier: " + s.shutdownLiveBoundCarriers());
    req(child.state != FiberState.DONE, "refused self-quiesce swept its own fiber");
    s.shutdown();
    req(!assoc.carrier().isAlive() && s.shutdownBoundQuiesced() && s.shutdownLiveBoundCarriers().isEmpty(),
        "post-refusal clean shutdown not quiesced");
    req(child.state == FiberState.DONE, "clean shutdown did not sweep: " + child.state);
  }
  private static void carrierFree() {
    s = new Scheduler(1);
    Fiber p = s.newFiber(0); s.block(p);
    req(s.quiesceBoundCarriers(1_000_000L), "carrier-free quiesce refused");
    req(s.shutdownBoundQuiesced() && s.shutdownLiveBoundCarriers().isEmpty(), "carrier-free outcome not recorded true");
    s.shutdown();
    req(p.state == FiberState.DONE, "quiesced shutdown did not sweep: " + p.state);
    req(s.shutdownBoundQuiesced(), "quiesced shutdown recorded refused");
  }
  private static void wedgedTimeout() throws Throwable {
    s = new Scheduler(1);
    CountDownLatch entered = new CountDownLatch(1), release = new CountDownLatch(1);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), ACTION, () -> {
      entered.countDown();
      try { release.await(); } catch (InterruptedException e) { Thread.currentThread().interrupt(); }
    });
    Fiber child = assoc.fiber();
    assoc.carrier().start();
    awaitLatch(entered, "wedged carrier never entered");
    long t0 = System.nanoTime();
    s.shutdown();
    long ms = (System.nanoTime() - t0) / 1_000_000L;
    req(ms < 8_000L, "wedged shutdown unbounded, ms=" + ms);
    req(!s.shutdownBoundQuiesced(), "wedged shutdown claimed quiesced");
    req(s.shutdownLiveBoundCarriers().contains(assoc.carrier().getName()),
        "wedged carrier not named: " + s.shutdownLiveBoundCarriers());
    req(assoc.carrier().isAlive(), "wedged carrier was force-stopped");
    req(child.state != FiberState.DONE, "refused shutdown swept wedged fiber (unsafe teardown)");
    release.countDown();
    joinDead(assoc.carrier(), "released wedged carrier stranded (stopped not observed)");
  }
}
