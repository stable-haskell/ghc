// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * W1.7-R3 mutant kill {@code wake-before-state-store} (W7-6 m7):
 * {@link Thunk#publish} must release-publish {@link Thunk#INDIRECTION}
 * <em>before</em> waking waiters, otherwise a waiter that re-enters in the
 * window still sees {@link Thunk#BLACKHOLE} and parks forever (lost wakeup).
 *
 * <p>The window is nanoseconds wide (8000 stress trials never hit it), so the
 * test pauses the publisher on the {@link Thunk.PublishGateForTest} between
 * the store and the wake and asserts the waiter is still parked there. Green
 * on the tip; red with the single-hunk scratch mutant (the
 * {@code wakeWaiters()} line moved above the state store), where the waiter
 * is already woken at the gate.
 */
public final class ThunkPublishOrderCheck {
  private ThunkPublishOrderCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    Con value = con42();
    Thunk t = new Thunk(new ConstBody(value).entry());
    if (!t.tryClaimForTest()) {
      check("publish-order: claim", false, "claim failed");
      return;
    }
    // Bare fiber: the wake completes synchronously under RtsLock, so the
    // waiter's parked/woken state at the gate is a deterministic witness of
    // the publish order. The ordering property itself is scheduler-free.
    Fiber w = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    w.pushInfo(Stop.frame(0, 0));
    w.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(w);
    if (!(st == Abi.BLOCK && w.blockedOn == t)) {
      check("publish-order: waiter parks", false, "st=" + st + " blockedOn=" + w.blockedOn);
      return;
    }
    check("publish-order: waiter parks", true, "");
    Thunk.PublishGateForTest gate = new Thunk.PublishGateForTest();
    Thunk.publishGateForTest = gate;
    Thread publisher = new Thread(() -> t.publish(value), "publish-order-publisher");
    try {
      publisher.start();
      boolean arrived = gate.arrived.await(30, TimeUnit.SECONDS);
      check("publish-order: publisher reached the gate", arrived, "timed out waiting at gate");
      if (!arrived) {
        return;
      }
      int stateAtGate;
      boolean parkedAtGate;
      Object blockedOn;
      synchronized (RtsLock.LOCK) {
        stateAtGate = t.stateAcquire();
        blockedOn = w.blockedOn;
        parkedAtGate = blockedOn == t && w.state == FiberState.BLOCKED;
      }
      check("publish-order: state stored before the gate",
          stateAtGate == Thunk.INDIRECTION,
          "state=" + stateAtGate);
      check("publish-order: waiter still parked at the gate (m7: wake-before-state-store)",
          parkedAtGate,
          "blockedOn=" + blockedOn + " state=" + w.state);
    } finally {
      gate.release.countDown();
      Thunk.publishGateForTest = null;
    }
    publisher.join(30000);
    check("publish-order: publisher finished", !publisher.isAlive(), "still alive after release");
    check("publish-order: waiter woken after release",
        w.blockedOn == null && w.state == FiberState.READY,
        "blockedOn=" + w.blockedOn + " state=" + w.state);
    check("publish-order: thunk indirected",
        t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("thunk-publish-order-cases " + passed);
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
