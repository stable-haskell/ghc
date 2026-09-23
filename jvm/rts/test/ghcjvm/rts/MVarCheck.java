// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * W1.3 MVar probes. O2T-4 first: value must be published before FULL so a
 * racing take cannot CONTINUE with null. Invoked from {@link OwnershipCheck}
 * (module gate) so this class needs no separate Makefile main entry.
 */
public final class MVarCheck {
  private MVarCheck() {}

  /** Stated sample from W1.2 verdict (null takes ~3–13 per 200000 on master). */
  public static final int O2T4_SAMPLE = 200_000;

  /**
   * FN note: historical rate ≥3/200000 ⇒ P(miss in one N) ≤ e^{−3} ≈ 0.05.
   * Tip must report 0 null CONTINUEs at this N.
   */
  public static final String O2T4_FN_BOUND =
      "N=200000; historical≥3/200000 ⇒ P(0|rate≥3/N)≤e^-3≈0.05; tip requires 0";

  /** Returns count of successful tryTake CONTINUEs that observed a null value. */
  public static int o2t4NullTakes(int rounds) {
    int nullContinues = 0;
    for (int i = 0; i < rounds; i++) {
      List<String> trace = Collections.synchronizedList(new ArrayList<>());
      MVar m = new MVar(trace);
      CountDownLatch go = new CountDownLatch(1);
      AtomicInteger putOk = new AtomicInteger(0);
      AtomicReference<Object> taken = new AtomicReference<>();
      AtomicInteger takeOk = new AtomicInteger(0);
      Thread putter =
          new Thread(
              () -> {
                await(go);
                Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
                f.r[1] = "V";
                m.tryPut(f);
                if (f.w[0] == 1) {
                  putOk.set(1);
                }
              },
              "o2t4-put");
      Thread taker =
          new Thread(
              () -> {
                await(go);
                Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
                for (int spin = 0; spin < 2_000_000; spin++) {
                  m.tryTake(f);
                  if (f.w[0] == 1) {
                    taken.set(f.r[0]);
                    takeOk.set(1);
                    return;
                  }
                  Thread.onSpinWait();
                }
              },
              "o2t4-take");
      putter.start();
      taker.start();
      go.countDown();
      join(putter);
      join(taker);
      if (putOk.get() == 1 && takeOk.get() == 1 && taken.get() == null) {
        nullContinues++;
      }
    }
    return nullContinues;
  }

  /** OwnershipCheck hook: fail if any null CONTINUE at {@link #O2T4_SAMPLE}. */
  static void o2t4ValueBeforeFull(OwnershipCheckHarness h) {
    int nulls = o2t4NullTakes(O2T4_SAMPLE);
    h.check(
        "O2T-4: value before FULL (null CONTINUE=" + nulls + "/" + O2T4_SAMPLE + ")",
        nulls == 0,
        "nullContinues=" + nulls + "; " + O2T4_FN_BOUND);
  }

  /**
   * GHC put-into-empty: all readers then one taker; cell EMPTY afterwards.
   * Readers are LIFO (head-inserted).
   */
  static void putHandOffReadersThenTaker(OwnershipCheckHarness h) {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber rOlder = s.newFiber(0);
    rOlder.next = ContinueResume.frame();
    Fiber rNewer = s.newFiber(0);
    rNewer.next = ContinueResume.frame();
    Fiber taker = s.newFiber(0);
    taker.next = ContinueResume.frame();
    h.check("hand-off: older read parks", m.read(rOlder) == Abi.BLOCK, "st");
    h.check("hand-off: newer read parks", m.read(rNewer) == Abi.BLOCK, "st");
    h.check("hand-off: take parks", m.take(taker) == Abi.BLOCK, "st");
    Fiber putter = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    putter.r[1] = "H";
    putter.next = ContinueResume.frame();
    h.check("hand-off: put CONTINUE", m.put(putter) == Abi.CONTINUE, "st");
    h.check("hand-off: EMPTY after taker", !m.isFull(), "still FULL");
    s.caps.get(0).drainInbox();
    h.check("hand-off: newer reader READY first (LIFO)", rNewer.state == FiberState.READY, "got " + rNewer.state);
    h.check("hand-off: older reader READY", rOlder.state == FiberState.READY, "got " + rOlder.state);
    h.check("hand-off: taker READY", taker.state == FiberState.READY, "got " + taker.state);
    h.check("hand-off: newer saw H", "H".equals(rNewer.r[0]), "got " + rNewer.r[0]);
    h.check("hand-off: older saw H", "H".equals(rOlder.r[0]), "got " + rOlder.r[0]);
    h.check("hand-off: taker saw H", "H".equals(taker.r[0]), "got " + taker.r[0]);
  }

  /** Take refill from a waiting putter leaves FULL. */
  static void takeRefillLeavesFull(OwnershipCheckHarness h) {
    Scheduler s = new Scheduler(1);
    MVar m = new MVar(s.trace);
    Fiber putter = s.newFiber(0);
    putter.r[1] = "R";
    putter.next = ContinueResume.frame();
    // Fill, park a second putter, then take — refill from putter.
    Fiber seed = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    seed.r[1] = "S";
    m.put(seed);
    h.check("refill: first put FULL", m.isFull(), "empty");
    h.check("refill: second put parks", m.put(putter) == Abi.BLOCK, "st");
    Fiber taker = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    taker.next = ContinueResume.frame();
    h.check("refill: take CONTINUE", m.take(taker) == Abi.CONTINUE, "st");
    h.check("refill: took seed", "S".equals(taker.r[0]), "got " + taker.r[0]);
    h.check("refill: FULL after putter hand-off", m.isFull(), "empty");
    s.caps.get(0).drainInbox();
    h.check("refill: putter READY", putter.state == FiberState.READY, "got " + putter.state);
    Fiber take2 = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    h.check("refill: second take gets R", m.take(take2) == Abi.CONTINUE && "R".equals(take2.r[0]),
        "got " + take2.r[0]);
  }

  /** Minimal check sink so MVarCheck does not depend on OwnershipCheck privates. */
  interface OwnershipCheckHarness {
    void check(String name, boolean ok, String detail);
  }

  private static void await(CountDownLatch go) {
    try {
      go.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }

  private static void join(Thread t) {
    try {
      t.join(30_000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
  }

}
