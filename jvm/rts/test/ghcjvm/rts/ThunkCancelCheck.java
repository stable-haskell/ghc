// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W1.7-R3 LOW-2: {@link Thunk#cancel} must return {@link CancelResult#LOST}
 * when a black-hole wake is already in flight (the wait completed), per the
 * freeze §3.3 contract ({@code REMOVED} means "unlinked; wait did not
 * complete"). Hand-planted harness pins ({@code blockedOn} without a link)
 * still report {@code REMOVED}.
 *
 * <p>Uses only pre-existing RTS APIs so it compiles against the base (red
 * there: the in-flight cancel reports {@code REMOVED}) and the tip (green).
 */
public final class ThunkCancelCheck {
  private ThunkCancelCheck() {}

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

  public static void main(String[] args) {
    wakeInFlightIsLost();
    handPinStillRemoved();
    linkedWaiterRemoved();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("thunk-cancel-cases " + passed);
  }

  private static Fiber newUnqueued(Scheduler s) {
    Fiber f = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(f);
    }
    f.yieldToScheduler = false;
    return f;
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  private static void wakeInFlightIsLost() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      if (!t.tryClaimForTest()) {
        check("cancel: claim", false, "claim failed");
        return;
      }
      Fiber w = newUnqueued(s);
      w.next = new EnterThunk(t).entry();
      int st = Dispatcher.run(w);
      if (!(st == Abi.BLOCK && w.blockedOn == t)) {
        check("cancel: waiter parks", false, "st=" + st + " blockedOn=" + w.blockedOn);
        return;
      }
      check("cancel: waiter parks", true, "");
      Object tokenBefore = w.waitToken;
      t.publish(value);
      CancelResult r = w.clearBlockForAsync();
      check("cancel: wake in flight is LOST",
          r == CancelResult.LOST,
          "result=" + r + " tokenBefore=" + (tokenBefore != null));
      s.caps.get(0).drainInbox();
      check("cancel: wake still applies after LOST",
          w.state == FiberState.READY && w.blockedOn == null && w.waitToken == null,
          "state=" + w.state + " blockedOn=" + w.blockedOn + " token=" + w.waitToken);
      if (!s.ready(w)) {
        check("cancel: waiter completes with value after LOST", false, "ready refused");
        return;
      }
      s.runUntilIdle();
      check("cancel: waiter completes with value after LOST",
          w.state == FiberState.DONE && w.r[0] == value,
          "state=" + w.state + " r0=" + w.r[0]);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void handPinStillRemoved() {
    Thunk t = new Thunk(new ConstBody(con42()).entry());
    t.tryClaimForTest();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.blockedOn = t;
    f.state = FiberState.BLOCKED;
    CancelResult r = f.clearBlockForAsync();
    check("cancel: hand pin still REMOVED",
        r == CancelResult.REMOVED && f.blockedOn == null && f.state == FiberState.READY,
        "result=" + r + " blockedOn=" + f.blockedOn + " state=" + f.state);
  }

  private static void linkedWaiterRemoved() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      if (!t.tryClaimForTest()) {
        check("cancel: linked claim", false, "claim failed");
        return;
      }
      Fiber w = newUnqueued(s);
      w.next = new EnterThunk(t).entry();
      int st = Dispatcher.run(w);
      if (!(st == Abi.BLOCK && w.blockedOn == t)) {
        check("cancel: linked waiter parks", false, "st=" + st);
        return;
      }
      check("cancel: linked waiter parks", true, "");
      CancelResult r = w.clearBlockForAsync();
      check("cancel: linked waiter REMOVED",
          r == CancelResult.REMOVED && w.blockedOn == null && w.state == FiberState.READY,
          "result=" + r + " blockedOn=" + w.blockedOn + " state=" + w.state);
      t.publish(value);
      check("cancel: unlinked waiter untouched by publish",
          w.blockedOn == null && w.state == FiberState.READY,
          "blockedOn=" + w.blockedOn + " state=" + w.state);
    } finally {
      s.unbindCarrier(0);
    }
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
