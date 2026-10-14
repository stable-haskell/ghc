// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * In-process checks for {@link FdReadySafe}, the disjoint safe scalar {@code
 * fdReady} helper.
 *
 * <p>No arguments runs every check and exits 1 on any failure, printing one
 * {@code ok}/{@code FAIL} line per check. Everything runs in-process with no
 * stdin assumption (a live fd-0 read answer is asserted as set membership in
 * {@code {0, 1}}), no subprocess, no timing bound, and no fixture reuse: the
 * {@code -1}/errno-apply leg has no deterministic in-process trigger (the
 * worker never observes the caller flag and stdin failure is not injectable),
 * so the checks pin the reachable contract — immediate answers, explicit
 * outcomes, fault transfer, errno preservation, flag pass-through, concurrent
 * transfer integrity, submit-vs-death window, split submit/take, and lane
 * shape — exactly.
 */
public final class FdReadySafeCheck {
  private FdReadySafeCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] argv) {
    if (argv.length != 0) {
      System.err.println("usage: FdReadySafeCheck");
      System.exit(2);
      return;
    }
    immediate();
    explicitOutcome();
    faults();
    stdinAgnostic();
    flagPassThrough();
    try {
      concurrent();
    } catch (Exception e) {
      check("fdreadysafe: concurrent transfers", false, String.valueOf(e));
    }
    submitDeathRace();
    splitApi();
    laneShape();
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private static void immediate() {
    DeviceErrno.set(DeviceErrno.EBADF);
    long w1 = FdReadySafe.ready(1L, 1L, 0L, 0L);
    long w2 = FdReadySafe.ready(2L, 1L, 0L, 0L);
    check("fdreadysafe: write-poll fd1/fd2 answer 1",
        w1 == 1L && w2 == 1L, "w1=" + w1 + " w2=" + w2);
    check("fdreadysafe: success preserves caller errno",
        DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
  }

  private static void explicitOutcome() {
    DeviceErrno.set(DeviceErrno.EBADF);
    FdReadySafe.Outcome o = FdReadySafe.call(1L, 1L, 0L, 1L);
    check("fdreadysafe: call returns explicit 1 with placeholder errno 0",
        o.answer() == 1L && o.errno() == 0, "answer=" + o.answer() + " errno=" + o.errno());
    check("fdreadysafe: call touches no caller errno",
        DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
    FdReadySafe.Outcome sock = FdReadySafe.call(2L, 1L, 7L, 1L);
    check("fdreadysafe: isSock/msecs ignored on write-poll",
        sock.answer() == 1L && sock.errno() == 0,
        "answer=" + sock.answer() + " errno=" + sock.errno());
  }

  private static boolean refused(Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      return String.valueOf(e.getMessage()).startsWith("REFUSED: ");
    }
    return false;
  }

  private static void faults() {
    DeviceErrno.set(DeviceErrno.EBADF);
    boolean badFd = refused(() -> FdReadySafe.ready(99L, 0L, 0L, 0L))
        && refused(() -> FdReadySafe.call(99L, 0L, 0L, 0L));
    check("fdreadysafe: unknown fd faults through both entries", badFd, "no fault");
    boolean readOut = refused(() -> FdReadySafe.ready(1L, 0L, 0L, 0L))
        && refused(() -> FdReadySafe.call(1L, 0L, 0L, 0L));
    check("fdreadysafe: read-poll fd1 faults through both entries", readOut, "no fault");
    boolean writeIn = refused(() -> FdReadySafe.ready(0L, 1L, 0L, 0L))
        && refused(() -> FdReadySafe.call(0L, 1L, 0L, 0L));
    check("fdreadysafe: write-poll fd0 faults through both entries", writeIn, "no fault");
    boolean extreme = refused(() -> FdReadySafe.ready(Long.MIN_VALUE, 0L, 0L, 0L));
    check("fdreadysafe: extreme fd faults loudly", extreme, "no fault");
    check("fdreadysafe: faults preserve caller errno",
        DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
    check("fdreadysafe: faults leave a clear flag clear",
        !Thread.currentThread().isInterrupted(), "flag set");
  }

  private static void stdinAgnostic() {
    DeviceErrno.set(DeviceErrno.EBADF);
    long r = FdReadySafe.ready(0L, 0L, 0L, 0L);
    check("fdreadysafe: fd0 poll answers 0 or 1 under any stdin",
        r == 0L || r == 1L, "ret=" + r);
    check("fdreadysafe: fd0 poll preserves caller errno",
        DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
    FdReadySafe.Outcome o = FdReadySafe.call(0L, 0L, 0L, 0L);
    check("fdreadysafe: fd0 call outcome is explicit and consistent",
        (o.answer() == 0L || o.answer() == 1L) && o.errno() == 0,
        "answer=" + o.answer() + " errno=" + o.errno());
  }

  private static void flagPassThrough() {
    DeviceErrno.set(0);
    Thread.currentThread().interrupt();
    try {
      long w = FdReadySafe.ready(1L, 1L, 0L, 0L);
      boolean flagAfterWrite = Thread.currentThread().isInterrupted();
      long r = FdReadySafe.ready(0L, 0L, 0L, 0L);
      boolean flagAfterRead = Thread.currentThread().isInterrupted();
      int errno = DeviceErrno.get();
      check("fdreadysafe: set flag yields normal answers, never -1/EINTR",
          w == 1L && (r == 0L || r == 1L), "w=" + w + " r=" + r);
      check("fdreadysafe: set flag passes through untouched",
          flagAfterWrite && flagAfterRead, "write=" + flagAfterWrite + " read=" + flagAfterRead);
      check("fdreadysafe: set flag preserves caller errno",
          errno == 0, "errno=" + errno);
    } finally {
      // Test-only cleanup: consume the flag this check set, so the JVM flag
      // state is pristine for any later check in this process.
      Thread.interrupted();
    }
    check("fdreadysafe: test cleanup restored a clear flag",
        !Thread.currentThread().isInterrupted(), "flag set");
  }

  private static void concurrent() throws Exception {
    int threads = 8;
    int iters = 100;
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(threads);
    AtomicReference<String> bad = new AtomicReference<>();
    for (int k = 0; k < threads; k++) {
      final int lane = k;
      Thread t = new Thread(() -> {
        try {
          if (!start.await(30, TimeUnit.SECONDS)) {
            bad.compareAndSet(null, "start gate timeout");
            return;
          }
          for (int i = 0; i < iters; i++) {
            long w = FdReadySafe.ready(lane % 2 == 0 ? 1L : 2L, 1L, 0L, (long) (i & 1));
            if (w != 1L) {
              bad.compareAndSet(null, "mixed-up answer " + w);
              return;
            }
            try {
              FdReadySafe.call(99L, 0L, 0L, 0L);
              bad.compareAndSet(null, "missing fault");
              return;
            } catch (IllegalStateException e) {
              if (!String.valueOf(e.getMessage()).startsWith("REFUSED: ")) {
                bad.compareAndSet(null, "wrong fault: " + e.getMessage());
                return;
              }
            }
          }
        } catch (Throwable th) {
          bad.compareAndSet(null, String.valueOf(th));
        } finally {
          done.countDown();
        }
      });
      t.setDaemon(true);
      t.start();
    }
    start.countDown();
    boolean finished = done.await(120, TimeUnit.SECONDS);
    String detail = bad.get();
    check("fdreadysafe: concurrent transfers never mix up",
        finished && detail == null, !finished ? "join timeout" : String.valueOf(detail));
  }

  private static void submitDeathRace() {
    // Deterministic window: the hook injects death between the pre-check and
    // the enqueue on the same thread, and the fake worker stays alive but
    // never dequeues, so the outcome is fixed with no sleeps.
    RuntimeException injected = new RuntimeException("injected death");
    FdReadySafe.WorkerLane lane = new FdReadySafe.WorkerLane("device-fdready-race-test", false);
    FdReadySafe.PollTask task = new FdReadySafe.PollTask(1L, 1L, 0L, 0L);
    boolean threw = false;
    String detail = "";
    try {
      lane.submitAndAwait(task, () -> lane.workerDied(injected));
    } catch (IllegalStateException e) {
      threw = "fdready worker died".equals(e.getMessage());
      detail = String.valueOf(e.getMessage());
    } catch (Throwable th) {
      detail = "wrong: " + th;
    }
    check("fdreadysafe: submit-vs-death window fails loudly, never hangs", threw, detail);
    check("fdreadysafe: raced task removed, never stranded",
        lane.queue.isEmpty(), "queued=" + lane.queue.size());
    check("fdreadysafe: raced task gate never released",
        task.gate.availablePermits() == 0, "permits=" + task.gate.availablePermits());
    boolean laterFails = false;
    try {
      lane.submitAndAwait(new FdReadySafe.PollTask(1L, 1L, 0L, 0L));
    } catch (IllegalStateException e) {
      laterFails = "fdready worker died".equals(e.getMessage());
    } catch (Throwable th) {
      laterFails = false;
    }
    check("fdreadysafe: dead test lane fails later submitters", laterFails, "no fail");

    // Same window through the non-blocking split submit.
    FdReadySafe.WorkerLane lane2 = new FdReadySafe.WorkerLane("device-fdready-race-test-2", false);
    FdReadySafe.PollTask task2 = new FdReadySafe.PollTask(1L, 1L, 0L, 0L);
    boolean splitThrew = false;
    try {
      lane2.submitTask(task2, () -> lane2.workerDied(injected));
    } catch (IllegalStateException e) {
      splitThrew = "fdready worker died".equals(e.getMessage());
    } catch (Throwable th) {
      splitThrew = false;
    }
    check("fdreadysafe: split submit-vs-death window fails loudly", splitThrew, "no fail");
    check("fdreadysafe: split raced task removed, never stranded",
        lane2.queue.isEmpty(), "queued=" + lane2.queue.size());

    // Else branch: already taken when rechecked (drained and released), so
    // the recheck returns and the take observes the death error, never hangs.
    FdReadySafe.WorkerLane lane3 = new FdReadySafe.WorkerLane("device-fdready-race-test-3", false);
    FdReadySafe.PollTask task3 = new FdReadySafe.PollTask(1L, 1L, 0L, 0L);
    lane3.queue.add(task3);
    lane3.workerDied(injected);
    boolean recheckReturned = false;
    try {
      lane3.recheckAfterEnqueue(task3);
      recheckReturned = true;
    } catch (Throwable th) {
      recheckReturned = false;
    }
    check("fdreadysafe: recheck on taken task returns for released take",
        recheckReturned, "threw");
    boolean takeSeesDeath = false;
    try {
      FdReadySafe.tryTake(new FdReadySafe.PollHandle(task3));
    } catch (IllegalStateException e) {
      takeSeesDeath = "fdready worker died".equals(e.getMessage());
    } catch (Throwable th) {
      takeSeesDeath = false;
    }
    check("fdreadysafe: released take observes death, never hangs", takeSeesDeath, "no death");
  }

  private static void splitApi() {
    // Blocking take through the public split parks until the worker completes.
    DeviceErrno.set(DeviceErrno.EBADF);
    FdReadySafe.PollHandle h = FdReadySafe.submitPoll(1L, 1L, 0L, 0L);
    FdReadySafe.Outcome o = FdReadySafe.awaitPermit(h);
    check("fdreadysafe: split submit+await answers 1 with placeholder errno 0",
        o.answer() == 1L && o.errno() == 0, "answer=" + o.answer() + " errno=" + o.errno());
    check("fdreadysafe: split await preserves caller errno",
        DeviceErrno.get() == DeviceErrno.EBADF, "errno=" + DeviceErrno.get());
    boolean splitFault = false;
    try {
      FdReadySafe.awaitPermit(FdReadySafe.submitPoll(99L, 0L, 0L, 0L));
    } catch (IllegalStateException e) {
      splitFault = String.valueOf(e.getMessage()).startsWith("REFUSED: ");
    }
    check("fdreadysafe: split fault transfers loudly", splitFault, "no fault");

    // Non-blocking take on an incomplete handle returns null without parking.
    // The fake worker never completes, so null is deterministic with no sleeps.
    FdReadySafe.WorkerLane idle = new FdReadySafe.WorkerLane("device-fdready-idle-test", false);
    FdReadySafe.PollTask pending = new FdReadySafe.PollTask(1L, 1L, 0L, 0L);
    idle.submitTask(pending);
    FdReadySafe.Outcome p = FdReadySafe.tryTake(new FdReadySafe.PollHandle(pending));
    check("fdreadysafe: tryTake on incomplete handle returns null", p == null, "got=" + p);
    idle.workerDied(new RuntimeException("test cleanup"));

    // Non-blocking take on a synchronously completed handle returns the outcome.
    FdReadySafe.PollTask done = new FdReadySafe.PollTask(1L, 1L, 0L, 0L);
    try {
      done.runOnWorker();
    } catch (Throwable th) {
      done.error = th;
    } finally {
      done.gate.release();
    }
    FdReadySafe.Outcome d = FdReadySafe.tryTake(new FdReadySafe.PollHandle(done));
    check("fdreadysafe: tryTake on completed handle returns 1",
        d != null && d.answer() == 1L && d.errno() == 0, "got=" + d);
  }

  private static void laneShape() {
    // Touch the lane, then count its worker. Exactly one daemon with the
    // lane name: no per-call threads, no DeviceWorker reuse.
    FdReadySafe.ready(1L, 1L, 0L, 0L);
    int found = 0;
    boolean daemon = false;
    for (Thread t : Thread.getAllStackTraces().keySet()) {
      if ("device-fdready-poll".equals(t.getName())) {
        found++;
        daemon = t.isDaemon();
      }
    }
    check("fdreadysafe: exactly one daemon poll lane", found == 1 && daemon,
        "found=" + found + " daemon=" + daemon);
  }
}
