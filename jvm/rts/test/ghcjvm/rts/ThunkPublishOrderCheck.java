// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * W1.7-R3 R3-3 mutant kill {@code wake-before-state-store} (W7-6 m7):
 * {@link Thunk#publish} must release-publish {@link Thunk#INDIRECTION}
 * <em>before</em> waking waiters, otherwise a waiter that links in the
 * window still sees {@link Thunk#BLACKHOLE} and parks forever (lost wakeup).
 *
 * <p>A real race test: per trial, waiter threads hammer {@link Thunk#enter}
 * with fresh bare fibers (never cancelled) while the main thread publishes.
 * Every parked fiber must be woken: on a correct publish this is airtight
 * (a park either links before the wake section and is woken, or re-checks
 * under the lock after it and sees the store), while the m7 order strands
 * waiters that link after the wake but re-check before the store. No
 * production hook, no planted gate.
 *
 * <p>Bounded and seed-free: fixed trial/waiter/trailing constants below,
 * no randomness, no wall-clock dependence for correctness (timeouts are
 * fail-safe only).
 */
public final class ThunkPublishOrderCheck {
  private ThunkPublishOrderCheck() {}

  /** Trials; each publishes one fresh claimed thunk under hammering. */
  private static final int TRIALS = 3000;
  /** Waiter threads hammering each trial. */
  private static final int WAITERS = 2;
  /** Extra attempts per waiter after first observing INDIRECTION. */
  private static final int TRAIL = 16;
  /** Unobserved-attempt backoff cap (scheduling-stall safety). */
  private static final int SPIN_CAP = 65536;
  /** Publish-hold bound waiting for waiter overlap, nanos. */
  private static final long OVERLAP_NANOS = 100_000_000L;
  /** Per-trial waiter-finish bound, nanos (fail-safe). */
  private static final long FINISH_NANOS = 30_000_000_000L;

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static long totalAttempts;
  private static long totalParks;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** One trial's shared handoff between the publisher and the waiters. */
  private static final class Holder {
    final Thunk thunk;
    final Info entry;
    final List<Fiber>[] parked;
    final AtomicInteger firstAttempts = new AtomicInteger();
    final AtomicInteger finished = new AtomicInteger();
    volatile int badStatus = -1;

    @SuppressWarnings("unchecked")
    Holder(Thunk thunk, Info entry) {
      this.thunk = thunk;
      this.entry = entry;
      this.parked = (List<Fiber>[]) new List<?>[WAITERS];
      for (int w = 0; w < WAITERS; w++) {
        parked[w] = new ArrayList<>();
      }
    }
  }

  private static final AtomicReference<Holder> CURRENT = new AtomicReference<>();
  private static volatile boolean stop;

  public static void main(String[] args) throws Exception {
    Con value = con42();
    Info bodyEntry = new ConstBody(value).entry();
    Thread[] threads = new Thread[WAITERS];
    for (int w = 0; w < WAITERS; w++) {
      final int id = w;
      threads[w] = new Thread(() -> waiterLoop(id), "publish-order-waiter-" + w);
      threads[w].setDaemon(true);
      threads[w].start();
    }
    int acked = 0;
    int stuck = 0;
    int stuckTrial = -1;
    int badStatus = -1;
    int badTrial = -1;
    int indirected = 0;
    try {
      for (int trial = 0; trial < TRIALS; trial++) {
        Thunk t = new Thunk(bodyEntry);
        if (!t.tryClaimForTest()) {
          check("publish-order: claim", false, "trial " + trial);
          return;
        }
        Holder h = new Holder(t, new EnterThunk(t).entry());
        CURRENT.set(h);
        // Overlap: hold the publish until every waiter is mid-hammer
        // (bounded; waiters may legitimately be descheduled).
        long overlapEnd = System.nanoTime() + OVERLAP_NANOS;
        while (h.firstAttempts.get() < WAITERS && System.nanoTime() < overlapEnd) {
          Thread.onSpinWait();
        }
        t.publish(value);
        if (t.stateAcquire() == Thunk.INDIRECTION) {
          indirected++;
        }
        long finishEnd = System.nanoTime() + FINISH_NANOS;
        while (h.finished.get() < WAITERS && System.nanoTime() < finishEnd) {
          Thread.onSpinWait();
        }
        CURRENT.set(null);
        if (h.finished.get() < WAITERS) {
          check("publish-order: trial ack", false, "trial " + trial + " waiters stuck");
          return;
        }
        acked++;
        if (h.badStatus != -1 && badTrial < 0) {
          badStatus = h.badStatus;
          badTrial = trial;
        }
        for (int w = 0; w < WAITERS; w++) {
          for (Fiber f : h.parked[w]) {
            if (f.blockedOn != null || f.state == FiberState.BLOCKED) {
              stuck++;
              if (stuckTrial < 0) {
                stuckTrial = trial;
              }
            }
          }
        }
      }
    } finally {
      stop = true;
      for (Thread th : threads) {
        th.join(30000);
      }
    }
    System.out.println(
        "publish-order: trials=" + acked + " attempts=" + totalAttempts + " parks=" + totalParks);
    check("publish-order: all trials acked", acked == TRIALS, "acked=" + acked);
    check("publish-order: thunks indirected", indirected == acked, "indirected=" + indirected);
    check("publish-order: waiter statuses clean",
        badTrial < 0, "status=" + badStatus + " trial=" + badTrial);
    check("publish-order: no stuck waiter (m7: wake-before-state-store)",
        stuck == 0, "stuck=" + stuck + " firstTrial=" + stuckTrial);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("thunk-publish-order-cases " + passed);
  }

  private static void waiterLoop(int id) {
    Holder last = null;
    while (!stop) {
      Holder h = CURRENT.get();
      if (h == null || h == last) {
        Thread.onSpinWait();
        continue;
      }
      last = h;
      hammer(h, id);
      h.finished.incrementAndGet();
    }
  }

  private static void hammer(Holder h, int id) {
    List<Fiber> box = h.parked[id];
    boolean observed = false;
    boolean marked = false;
    int trailing = 0;
    int attempts = 0;
    long localAttempts = 0;
    long localParks = 0;
    while (true) {
      if (h.thunk.stateAcquire() == Thunk.INDIRECTION) {
        observed = true;
      }
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      f.next = h.entry;
      int st = h.thunk.enter(f);
      localAttempts++;
      if (!marked) {
        marked = true;
        h.firstAttempts.incrementAndGet();
      }
      if (st == Abi.BLOCK) {
        box.add(f);
        localParks++;
      } else if (st != Abi.RETURN) {
        h.badStatus = st;
        break;
      }
      if (observed && ++trailing > TRAIL) {
        break;
      }
      if (!observed && ++attempts > SPIN_CAP) {
        attempts = 0;
        Thread.yield();
      }
    }
    synchronized (ThunkPublishOrderCheck.class) {
      totalAttempts += localAttempts;
      totalParks += localParks;
    }
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "const-thunk");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
