// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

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
    noRetentionAfterPublish();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("thunk-cancel-cases " + passed);
  }

  private static Fiber newUnqueued(Scheduler s) {
    Fiber f = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      if (s.caps.get(0).runq.remove(f)) {
        f.runQueueCap = -1;
      }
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

  /**
   * W1.7-R3 R3-1 (reviewer P1 shape): after publish + drain, the thunk must
   * retain no per-waiter state, and a cancel that only matches a finished
   * waiter must not report {@link CancelResult#LOST}. The white-box probe is
   * reflection over {@link Thunk}'s fields (no production hook): red while
   * the {@code wakesInFlight} map exists, green with the map-free stateless
   * cancel.
   */
  private static void noRetentionAfterPublish() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      if (!t.tryClaimForTest()) {
        check("cancel: retention claim", false, "claim failed");
        return;
      }
      List<Fiber> waiters = new ArrayList<>();
      for (int i = 0; i < 50; i++) {
        Fiber w = s.newFiber(0);
        w.next = new EnterThunk(t).entry();
        waiters.add(w);
      }
      s.runUntilIdle();
      boolean allParked = true;
      for (Fiber w : waiters) {
        allParked &= w.blockedOn == t && w.state == FiberState.BLOCKED;
      }
      if (!allParked) {
        check("cancel: retention waiters park", false, "not all 50 parked");
        return;
      }
      check("cancel: retention waiters park", true, "");
      t.publish(value);
      s.runUntilIdle();
      boolean allDone = true;
      for (Fiber w : waiters) {
        allDone &= w.state == FiberState.DONE;
      }
      check("cancel: retention waiters complete", allDone, "not all DONE after publish");
      int retained = retainedWaiterCount(t);
      check("cancel: no retained wake state after publish",
          retained == 0, "retained=" + retained);
      // A finished waiter re-pinned by hand (blockedOn, no token) must take
      // the REMOVED arm; a stale map entry would report LOST instead.
      Fiber finished = waiters.get(0);
      finished.blockedOn = t;
      CancelResult r = t.cancel(finished, null);
      finished.blockedOn = null;
      check("cancel: finished waiter is not LOST",
          r == CancelResult.REMOVED, "result=" + r);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Count waiters retained by any map/collection field on the thunk. */
  private static int retainedWaiterCount(Thunk t) {
    int n = 0;
    for (Field f : Thunk.class.getDeclaredFields()) {
      if (!Map.class.isAssignableFrom(f.getType())
          && !java.util.Collection.class.isAssignableFrom(f.getType())) {
        continue;
      }
      try {
        f.setAccessible(true);
        Object v = f.get(t);
        if (v instanceof Map<?, ?> m) {
          n += m.size();
        } else if (v instanceof java.util.Collection<?> c) {
          n += c.size();
        }
      } catch (ReflectiveOperationException e) {
        throw new AssertionError(e);
      }
    }
    return n;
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
