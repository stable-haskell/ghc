// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.awaitBlocked;
import static ghcjvm.rts.AdjWake129Support.freeAll;
import static ghcjvm.rts.AdjWake129Support.pump;
import static ghcjvm.rts.AdjWake129Support.req;
import static ghcjvm.rts.AdjWake129Support.runOne;
import static ghcjvm.rts.AdjWake129Support.startChain;
import static ghcjvm.rts.AdjWake129Support.summary;
import static ghcjvm.rts.AdjWake129Support.timed;

import ghcjvm.rts.AdjWake129Codes.DelayLeaf;
import ghcjvm.rts.AdjWake129Codes.Sink;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Timer-wake triad for adjustor callbacks (fib129): a nested callback
 * chain wakes through the complete settle ancestry to the carrier loop,
 * a single-level wake lands, a timer cancelled before firing never runs
 * the leaf, and a stranger thread still cannot park another carrier's
 * fiber on the timer service.
 */
public final class AdjWake129Check {
  private AdjWake129Check() {}

  public static void main(String[] args) {
    int passed = 0;
    int failed = 0;
    if (runOne("regression.nested-callback-timer-wake", AdjWake129Check::nestedWake)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("positive.single-callback-timer-wake", AdjWake129Check::singleWake)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("negative.nested-timer-cancelled-before-fire", AdjWake129Check::cancelledWake)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("negative.foreign-carrier-timer-refused", AdjWake129Check::foreignCarrier)) {
      passed++;
    } else {
      failed++;
    }
    summary("adjwake129", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void nestedWake() throws Throwable {
    Scheduler sch = timed();
    Sink sink = new Sink();
    DelayLeaf leaf = new DelayLeaf(50_000L);
    Addr[] stubs = new Addr[2];
    Thread carrier = startChain(sch, sink, leaf, true, stubs);
    try {
      pump(sch, 10000L, () -> sink.outerW >= 0L && !carrier.isAlive());
      carrier.join(5000L);
      req(!carrier.isAlive() && sink.outerW > 0L,
          "nested wake stranded: outerW=" + sink.outerW + " alive=" + carrier.isAlive());
      req(leaf.calls.get() == 2 && carrier.getName().equals(leaf.thread),
          "leaf calls/thread=" + leaf.calls.get() + "/" + leaf.thread);
      req(sch.exitRequest == null, "spurious exit " + sch.exitRequest);
    } finally {
      sch.shutdown();
      freeAll(stubs);
    }
  }

  private static void singleWake() throws Throwable {
    Scheduler sch = timed();
    Sink sink = new Sink();
    DelayLeaf leaf = new DelayLeaf(50_000L);
    Addr[] stubs = new Addr[2];
    Thread carrier = startChain(sch, sink, leaf, false, stubs);
    try {
      pump(sch, 10000L, () -> sink.outerW >= 0L && !carrier.isAlive());
      carrier.join(5000L);
      req(!carrier.isAlive() && sink.outerW > 0L && leaf.calls.get() == 2,
          "single wake lost: outerW=" + sink.outerW + " calls=" + leaf.calls.get());
      req(carrier.getName().equals(leaf.thread) && sch.exitRequest == null,
          "leaf off carrier or spurious exit");
    } finally {
      sch.shutdown();
      freeAll(stubs);
    }
  }

  private static void cancelledWake() throws Throwable {
    Scheduler sch = timed();
    Sink sink = new Sink();
    DelayLeaf leaf = new DelayLeaf(60_000_000L);
    Addr[] stubs = new Addr[2];
    Thread carrier = startChain(sch, sink, leaf, true, stubs);
    try {
      awaitBlocked(leaf, sch);
      req(((TimerService.Handle) leaf.seen.blockedOn).cancelSelf(), "timer cancel refused");
      pump(sch, 400L, () -> false);
      req(leaf.calls.get() == 1 && sink.outerW < 0L && carrier.isAlive()
              && sch.exitRequest == null,
          "cancelled wake ran leaf: calls=" + leaf.calls.get() + " outerW=" + sink.outerW);
    } finally {
      sch.shutdown();
      carrier.join(5000L);
      freeAll(stubs);
    }
    req(!carrier.isAlive(), "carrier survived shutdown after cancel");
  }

  /** Negative: a thread that is neither the capability carrier nor the
   * fiber's bound carrier still refuses, with no park mutated. */
  private static void foreignCarrier() throws Throwable {
    Scheduler sch = timed();
    Fiber f = AdjWake129Support.parkable(sch);
    sch.bindCarrier(0);
    AtomicReference<Throwable> seen = new AtomicReference<>();
    Thread stranger = new Thread(
        () -> {
          try {
            sch.timers().armNanos(f, 1_000_000L);
          } catch (Throwable t) {
            seen.set(t);
          }
        },
        "adjwake129-stranger");
    try {
      stranger.start();
      stranger.join(10000L);
      req(!stranger.isAlive(), "stranger arm never returned");
      req(seen.get() instanceof IllegalStateException
              && String.valueOf(seen.get().getMessage())
                  .contains("foreign carrier parks fiber"),
          "stranger arm not refused, seen=" + seen.get());
      req(f.blockedOn == null && f.state != FiberState.BLOCKED,
          "refused arm parked the fiber");
    } finally {
      sch.shutdown();
    }
  }
}
