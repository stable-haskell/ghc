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
 * transfer integrity, and lane shape — exactly.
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
