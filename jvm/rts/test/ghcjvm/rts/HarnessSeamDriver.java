// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Minimal W1.1-r2 seam scaffold (joint contract): an external schedule drives
 * park → {@link Waker#postToOwner} → owner {@link Capability#drainInbox} without
 * relying on production {@link Scheduler#step()} alone for the wake apply.
 *
 * <p>W1.1-r2 owns the full harness and may replace/extend this class.
 */
public final class HarnessSeamDriver {
  private HarnessSeamDriver() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    FAILURES.clear();
    externalScheduleParkPostDrain();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("harness-seam-ok");
  }

  /**
   * External schedule: park under Dispatcher, post from schedule, owner drain,
   * then re-enter Dispatcher for the second park (F7D-1 ledger shape).
   */
  private static void externalScheduleParkPostDrain() {
    Scheduler s = new Scheduler(1);
    AtomicInteger parks = new AtomicInteger();
    Blocker b =
        new Blocker() {
          @Override
          public Interruptibility interruptibility() {
            return Interruptibility.INTERRUPTIBLE;
          }

          @Override
          public void link(Fiber fiber, WaitEdge edge) {}

          @Override
          public CancelResult cancel(Fiber fiber, Object token) {
            return CancelResult.REMOVED;
          }
        };
    Fiber f = s.newFiber(0);
    f.next = parkCode(b, parks, "seam-1", 100L);
    // Schedule step 1: run until BLOCK (park).
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.pollFirst();
    }
    int first = Dispatcher.run(f);
    check("seam: park returns BLOCK", first == Abi.BLOCK, "st=" + first);
    check("seam: state BLOCKED", f.state == FiberState.BLOCKED, "got " + f.state);
    Object token = f.waitToken;
    check("seam: token bound", token != null, "null");

    // Schedule step 2: foreign/harness posts (does not call ready).
    s.postToOwner(f, new MessageWakeup(f, token));
    check(
        "seam: posted",
        s.trace.stream().anyMatch(t -> t.startsWith("post MessageWakeup")),
        "trace=" + s.trace);

    // Schedule step 3: owner drain (not production step()).
    s.caps.get(0).drainInbox();
    check("seam: owner drain READY", f.state == FiberState.READY, "got " + f.state);
    check("seam: on runq", s.caps.get(0).runq.contains(f), "missing");

    // Schedule step 4: dispatch again — must repark without throwing.
    f.next = parkCode(b, parks, "seam-2", 101L);
    boolean threw = false;
    int second = Abi.FAULT;
    try {
      second = Dispatcher.run(f);
    } catch (IllegalStateException e) {
      threw = true;
    }
    check("seam: second park no throw", !threw, "IllegalStateException");
    check("seam: second BLOCK", second == Abi.BLOCK, "st=" + second);
    check("seam: parked twice", parks.get() == 2, "parks=" + parks.get());
  }

  private static Info parkCode(Blocker b, AtomicInteger parks, String name, long tok) {
    return Info.block(
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            fiber.next = ReEnter.frame();
            WaitEdge edge =
                new WaitEdge(
                    WaitEdge.Kind.MVAR,
                    WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                    name,
                    fiber,
                    tok);
            Fiber.park(fiber, b, edge);
            parks.incrementAndGet();
            return Abi.BLOCK;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
          }
        },
        0,
        Abi.FUNCTION,
        name,
        0,
        0,
        0,
        0);
  }
}
