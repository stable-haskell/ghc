// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Scheduler-atomic bound fork publication and dequeue eligibility
 * (slot bound61): a forkOS child is flag+attach+register published under
 * RtsLock, is refused by every dequeue path on carriers other than its
 * own, and refuses fail-closed on null/DONE/foreign-carrier inputs.
 * No carrier dispatch loop is exercised -- the carrier body here only
 * proves takeNext eligibility inside the entry/exit bracket.
 */
public final class BoundFork61Check {
  private BoundFork61Check() {}

  private static int passed, failed;
  private static Scheduler s;
  private static final Object ACTION = new Object();

  private interface Case { void run() throws Throwable; }

  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.bound-child-skipped-in-place", BoundFork61Check::regressionSkip);
      run("positive.eligible-on-own-carrier", BoundFork61Check::positiveOwnCarrier);
      run("negative.null-and-done-refused", BoundFork61Check::negativeInputs);
      run("negative.foreign-entry-and-verdicts", BoundFork61Check::negativeForeign);
    } finally {
      s.shutdown();
    }
    System.out.println("bound61 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }

  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }

  private static void req(boolean c, String d) {
    if (!c) throw new AssertionError(d);
  }

  private static boolean queued(Fiber f) {
    synchronized (RtsLock.LOCK) {
      return s.caps.get(0).runq.contains(f);
    }
  }

  private static void regressionSkip() {
    Fiber parent = s.newFiber(0);
    s.block(parent);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(parent, ACTION);
    Fiber child = assoc.fiber();
    req(child.osBound, "child not flagged bound at publication");
    req(assoc.task().boundFiber() == child, "task not attached to child");
    req(assoc.task().boundCarrier() == assoc.carrier(), "task carrier mismatch");
    req(queued(child), "child not queued at publication");
    Fiber sibling = ForkOps.fork(parent, ACTION).fiber;
    Fiber taken = s.takeNext(s.caps.get(0));
    req(taken == sibling, "main carrier took bound child or wrong fiber: " + taken);
    req(queued(child), "bound child dropped from queue by skip");
    req(s.takeNext(s.caps.get(0)) == null, "bound-only queue reported work on main carrier");
    req(queued(child), "bound child lost after bound-only takeNext");
  }

  private static void positiveOwnCarrier() throws Throwable {
    Fiber parent = s.newFiber(0);
    s.block(parent);
    AtomicReference<Fiber> taken = new AtomicReference<>();
    AtomicLong boundProof = new AtomicLong(-1L);
    AtomicReference<ThreadOps.ForkOsThread> self = new AtomicReference<>();
    ThreadOps.ForkOsThread assoc =
        ThreadOps.forkOS_createThread(
            parent,
            ACTION,
            () -> {
              ThreadOps.ForkOsThread a = self.get();
              taken.set(s.takeNext(s.caps.get(0)));
              boundProof.set(ThreadOps.isCurrentThreadBound(a.fiber(), a.task(), a.bound()));
            });
    self.set(assoc);
    req(!assoc.carrier().isAlive(), "carrier started by createThread");
    assoc.carrier().start();
    assoc.carrier().join(10_000L);
    req(!assoc.carrier().isAlive(), "carrier did not exit bracket");
    req(taken.get() == assoc.fiber(), "own carrier did not take bound child: " + taken.get());
    req(boundProof.get() == 1L, "isCurrentThreadBound off carrier proof=" + boundProof.get());
    req(!assoc.fiber().osBound, "exit did not drop osBound");
    req(assoc.task().boundFiber() == null, "exit did not detach task");
  }

  private static void negativeInputs() {
    Fiber parent = s.newFiber(0);
    Fiber done = s.newFiber(0);
    s.block(done);
    done.state = FiberState.DONE;
    int before;
    synchronized (RtsLock.LOCK) { before = s.caps.get(0).runq.size(); }
    req(refuses(() -> ThreadOps.forkOS_createThread(null, ACTION)), "null parent accepted");
    req(refuses(() -> ThreadOps.forkOS_createThread(parent, null)), "null action accepted");
    req(refuses(() -> ThreadOps.forkOS_createThread(done, ACTION)), "DONE parent accepted");
    synchronized (RtsLock.LOCK) {
      req(s.caps.get(0).runq.size() == before, "refused fork mutated runq");
    }
  }

  private static void negativeForeign() {
    Fiber parent = s.newFiber(0);
    s.block(parent);
    ThreadOps.ForkOsThread assoc = ThreadOps.forkOS_createThread(parent, ACTION);
    Fiber child = assoc.fiber();
    req(refuses(() -> ThreadOps.forkOS_entry(assoc)), "foreign-carrier entry accepted");
    req(refuses(() -> ThreadOps.forkOS_exit(assoc)), "foreign-carrier exit accepted");
    Thread main = Thread.currentThread();
    req(child.osBound, "foreign refusal mutated osBound");
    req(!BoundTaskEligibility.queueBoundEligible(child, assoc.task(), main),
        "queueBoundEligible true off carrier");
    req(BoundTaskEligibility.helperVerdict(child, assoc.task())
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK,
        "helperVerdict not BOUND_FIBER_OFF_TASK");
    req(ThreadOps.isCurrentThreadBound(child, assoc.task(), assoc.bound()) == 0L,
        "bound proof non-zero off carrier");
  }

  private static boolean refuses(Runnable r) {
    try {
      r.run();
      return false;
    } catch (RuntimeException e) {
      return true;
    }
  }
}
