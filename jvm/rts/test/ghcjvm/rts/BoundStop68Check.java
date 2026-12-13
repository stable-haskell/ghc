// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.LockSupport;
/** Bounded safe shutdown (boundstop68): regression parked carrier dead at shutdown return; positive dispatching carrier finishes first and carrier-free quiesces; negative wedged carrier bounded+named+never force-stopped, owned-dispatcher quiesce refuses fast. */
public final class BoundStop68Check {
  private BoundStop68Check() {}
  private static Scheduler s;
  private static int passed, failed;
  private static final Object ACTION = new Object();
  static final class Probe extends Code {
    static final int BLOCK = 0, SLEEP_BLOCK = 1, REFUSE = 2;
    final int mode;
    final AtomicLong runs = new AtomicLong(), refuseMs = new AtomicLong(-1L);
    final CountDownLatch entered = new CountDownLatch(1), done = new CountDownLatch(1);
    final AtomicBoolean refuseResult = new AtomicBoolean(true);
    final Info info, retInfo;
    Probe(int mode) {
      this.mode = mode;
      info = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<boundstop68>", 0, 1, 0, 0, 0);
      retInfo = Info.blockWithFormal(this, 0, Abi.RETURN_POINT, "<boundstop68-ret>", 0, 1, 0, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      long n = runs.incrementAndGet();
      entered.countDown();
      if (mode == SLEEP_BLOCK) {
        try { Thread.sleep(250L); } catch (InterruptedException e) { Thread.currentThread().interrupt(); }
      } else if (mode == REFUSE) {
        long t0 = System.nanoTime();
        refuseResult.set(s.quiesceBoundCarriers(10_000_000_000L));
        refuseMs.set((System.nanoTime() - t0) / 1_000_000L);
        done.countDown();
      }
      if (n == 1L) { f.next = retInfo; f.state = FiberState.BLOCKED; return Abi.BLOCK; }
      return Abi.DONE;
    }
    @Override public Info info(int label) { return info; }
  }
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    try {
      run("regression.parked-carrier-dead-at-return", BoundStop68Check::parked);
      run("positive.dispatching-carrier-finishes-first", BoundStop68Check::dispatching);
      run("positive.carrier-free-quiesced", BoundStop68Check::noCarriers);
      run("negative.wedged-bounded-and-named", BoundStop68Check::wedged);
      run("negative.dispatcher-refuses-fast", BoundStop68Check::dispatcherRefuses);
    } finally { System.out.println("boundstop68 passed=" + passed + " failed=" + failed); }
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
  private static ThreadOps.ForkOsThread wedgedCarrier(CountDownLatch entered, CountDownLatch release) {
    return ThreadOps.forkOS_createThread(blockedParent(), ACTION, () -> {
      entered.countDown();
      try { release.await(); } catch (InterruptedException e) { Thread.currentThread().interrupt(); }
    });
  }
  private static void parked() throws Throwable {
    s = new Scheduler(1);
    Probe probe = new Probe(Probe.BLOCK);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
    assoc.carrier().start();
    awaitLatch(probe.entered, "bound child never dispatched");
    awaitWaiting(assoc.carrier(), "carrier never parked after BLOCK");
    s.shutdown();
    req(!assoc.carrier().isAlive(), "parked carrier alive at shutdown return");
    req(s.shutdownBoundQuiesced() && s.shutdownLiveBoundCarriers().isEmpty(), "parked shutdown not cleanly quiesced");
    req(probe.runs.get() == 1L, "bound child ran " + probe.runs.get() + " times");
  }
  private static void dispatching() throws Throwable {
    s = new Scheduler(1);
    Probe probe = new Probe(Probe.SLEEP_BLOCK);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
    assoc.carrier().start();
    awaitLatch(probe.entered, "dispatching child never entered");
    s.shutdown();
    req(!assoc.carrier().isAlive(), "dispatching carrier alive at shutdown return");
    req(s.shutdownBoundQuiesced(), "dispatching shutdown not quiesced");
    req(probe.runs.get() == 1L, "dispatching child ran " + probe.runs.get() + " times");
  }
  private static void noCarriers() {
    s = new Scheduler(1);
    long t0 = System.nanoTime();
    s.shutdown();
    req(s.shutdownBoundQuiesced() && s.shutdownLiveBoundCarriers().isEmpty(), "carrier-free shutdown not quiesced");
    req(System.nanoTime() - t0 < 5_000_000_000L, "carrier-free shutdown blocked");
  }
  private static void wedged() throws Throwable {
    s = new Scheduler(1);
    CountDownLatch entered = new CountDownLatch(1), release = new CountDownLatch(1);
    ThreadOps.ForkOsThread assoc = wedgedCarrier(entered, release);
    assoc.carrier().start();
    awaitLatch(entered, "wedged carrier never entered");
    long t0 = System.nanoTime();
    s.shutdown();
    long ms = (System.nanoTime() - t0) / 1_000_000L;
    req(ms < 8_000L, "wedged shutdown unbounded, ms=" + ms);
    req(!s.shutdownBoundQuiesced(), "wedged shutdown claimed quiesced");
    req(s.shutdownLiveBoundCarriers().contains(assoc.carrier().getName()), "wedged carrier not named: " + s.shutdownLiveBoundCarriers());
    req(assoc.carrier().isAlive(), "wedged carrier was force-stopped");
    release.countDown();
    joinDead(assoc.carrier(), "released wedged carrier stranded");
  }
  private static void dispatcherRefuses() throws Throwable {
    s = new Scheduler(1);
    CountDownLatch entered = new CountDownLatch(1), release = new CountDownLatch(1);
    ThreadOps.ForkOsThread peer = wedgedCarrier(entered, release);
    peer.carrier().start();
    awaitLatch(entered, "peer wedged carrier never entered");
    Probe probe = new Probe(Probe.REFUSE);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(blockedParent(), probe.info);
    assoc.carrier().start();
    awaitLatch(probe.done, "dispatcher quiesce never returned");
    req(!probe.refuseResult.get(), "owned dispatcher quiesced despite wedged peer");
    req(probe.refuseMs.get() >= 0L && probe.refuseMs.get() < 5_000L, "owned dispatcher blocked, ms=" + probe.refuseMs.get());
    req(peer.carrier().isAlive(), "wedged peer was force-stopped");
    awaitWaiting(assoc.carrier(), "dispatcher carrier never parked after BLOCK");
    release.countDown();
    joinDead(peer.carrier(), "released peer carrier stranded");
    s.shutdown();
    req(!assoc.carrier().isAlive() && s.shutdownBoundQuiesced(), "post-release shutdown not clean");
  }
}
