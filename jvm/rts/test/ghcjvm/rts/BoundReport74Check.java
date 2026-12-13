// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.locks.LockSupport;
/** Bound-carrier double-report triad (boundreport74): regression a fault/error child settled through BoundEntryOps no longer dumps an uncaught carrier trace on top of the parent fault; positive a clean child wakes the parent with the ref written and no trace; negative the outcome-free carrier and a throwing outcome consumer still report uncaught on stderr. */
public final class BoundReport74Check {
  private BoundReport74Check() {}
  private static Scheduler s;
  private static int passed, failed;
  private static final Object ACTION = new Object();
  static final class Probe extends Code {
    static final int CLEAN = 0, FAULT = 1, ERROR = 2;
    final AtomicLong runs = new AtomicLong();
    final AtomicReference<Thread> carrier = new AtomicReference<>();
    final AtomicLong refCell;
    final int mode;
    final Info info;
    Probe(AtomicLong refCell, int mode) {
      this.refCell = refCell; this.mode = mode;
      info = Info.blockWithFormal(this, 0, Abi.FUNCTION, "<boundreport74>", 0, 1, 0, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      runs.incrementAndGet(); carrier.set(Thread.currentThread());
      if (mode == FAULT) return f.fault("boundreport74 fault boom");
      if (mode == ERROR) throw new AssertionError("boundreport74 error boom");
      refCell.set(42L);
      return Abi.DONE;
    }
    @Override public Info info(int label) { return info; }
  }
  private static final class Cap implements AutoCloseable {
    final ByteArrayOutputStream baos = new ByteArrayOutputStream();
    final PrintStream prev = System.err;
    Cap() { System.setErr(new PrintStream(baos, true)); }
    @Override public void close() { System.err.flush(); System.setErr(prev); }
    String text() { System.err.flush(); return baos.toString(); }
  }
  private interface Case { void run() throws Throwable; }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.fault-child-no-uncaught", () -> boundChild(Probe.FAULT, "fault boom", -1L));
      run("regression.error-child-no-uncaught", () -> boundChild(Probe.ERROR, "error boom", -1L));
      run("positive.clean-child-no-uncaught", () -> boundChild(Probe.CLEAN, null, 42L));
      run("negative.outcome-free-still-uncaught", BoundReport74Check::outcomeFree);
      run("negative.outcome-failure-still-uncaught", BoundReport74Check::outcomeFailure);
      run("negative.consumer-failure-on-success-uncaught", BoundReport74Check::consumerFailure);
    } finally { s.shutdown(); }
    System.out.println("boundreport74 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber parkable() {
    Fiber p = s.newFiber(0);
    p.next = ContinueResume.frame();
    return p;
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
    req(parent.state == FiberState.DONE, "parent never settled, state=" + parent.state);
  }
  private static void boundChild(int mode, String faultPart, long expectRef) throws Throwable {
    AtomicLong ref = new AtomicLong(-1L);
    Probe probe = new Probe(ref, mode);
    Fiber parent = parkable();
    String err;
    try (Cap cap = new Cap()) {
      req(BoundEntryOps.enter(parent, StablePtrOps.make(probe.info)) == Abi.BLOCK, "did not park");
      awaitRun(probe);
      Thread carrier = probe.carrier.get();
      req(carrier != null, "child ran off a carrier");
      carrier.join(10_000L);
      req(!carrier.isAlive(), "bound carrier stranded (did not terminate)");
      driveParentToDone(parent);
      err = cap.text();
    }
    req(!err.contains("Exception in thread"), "uncaught carrier trace: " + err);
    req(probe.runs.get() == 1L, "action count " + probe.runs.get());
    req(ref.get() == expectRef, "ref=" + ref.get());
    if (faultPart == null) {
      req(parent.faultMessage() == null, "clean child faulted the parent: " + parent.faultMessage());
    } else {
      req(parent.faultMessage() != null && parent.faultMessage().contains(faultPart),
          "parent not faulted once with child failure, fault=" + parent.faultMessage());
    }
  }
  private static ThreadOps.ForkOsThread direct(Runnable body,
      java.util.function.Consumer<Throwable> outcome) {
    Fiber parent = s.newFiber(0);
    s.block(parent);
    return outcome == null
        ? ThreadOps.forkOS_createThread(parent, ACTION, body)
        : ThreadOps.forkOS_createThread(parent, ACTION, body, outcome);
  }
  private static String runCarrier(ThreadOps.ForkOsThread assoc) throws Throwable {
    String err;
    try (Cap cap = new Cap()) {
      assoc.carrier().start();
      assoc.carrier().join(10_000L);
      err = cap.text();
    }
    req(!assoc.carrier().isAlive(), "carrier stranded (did not terminate)");
    return err;
  }
  private static void outcomeFree() throws Throwable {
    ThreadOps.ForkOsThread assoc = direct(
        () -> { throw new IllegalStateException("boundreport74 outcome-free boom"); }, null);
    String err = runCarrier(assoc);
    req(err.contains("Exception in thread \"ghcjvm-forkOS-"), "no uncaught header: " + err);
    req(err.contains("boundreport74 outcome-free boom"), "uncaught trace lost the failure: " + err);
  }
  private static void outcomeFailure() throws Throwable {
    ThreadOps.ForkOsThread assoc = direct(
        () -> { throw new IllegalStateException("boundreport74 body boom"); },
        t -> { throw new IllegalStateException("boundreport74 outcome boom"); });
    String err = runCarrier(assoc);
    req(err.contains("Exception in thread \"ghcjvm-forkOS-"), "no uncaught header: " + err);
    req(err.contains("boundreport74 body boom"), "primary lost: " + err);
    req(err.contains("boundreport74 outcome boom"), "consumer failure swallowed: " + err);
  }
  private static void consumerFailure() throws Throwable {
    AtomicLong ran = new AtomicLong();
    ThreadOps.ForkOsThread assoc = direct(
        ran::incrementAndGet,
        t -> { throw new IllegalStateException("boundreport74 consumer boom"); });
    String err = runCarrier(assoc);
    req(ran.get() == 1L, "body did not run exactly once, runs=" + ran.get());
    req(err.contains("Exception in thread \"ghcjvm-forkOS-"), "no uncaught header: " + err);
    req(err.contains("boundreport74 consumer boom"), "consumer failure swallowed: " + err);
  }
}
