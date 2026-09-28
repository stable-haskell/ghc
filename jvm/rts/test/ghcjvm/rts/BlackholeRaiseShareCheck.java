// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W1.7-R3 W7-3: a synchronous exception inside a thunk must update it to
 * re-raise (GHC {@code raiseExceptionHelper} installs a raise closure), not
 * revert it to {@link Thunk#UNEVALUATED}.
 *
 * <p>RTS twin of the compiled {@code ExcShare} probe (thunk increments a
 * counter, then {@code raise#}; forced twice under {@code catch#}): the body
 * must run once and the second force must re-raise the <em>same</em>
 * exception. Uses only pre-existing RTS APIs so it compiles against the base
 * (red there) and the tip (green).
 */
public final class BlackholeRaiseShareCheck {
  private BlackholeRaiseShareCheck() {}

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
    singleFiberTwice();
    waiterReRaises();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("blackhole-raise-share-cases " + passed);
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static void singleFiberTwice() {
    CountingRaiser body = new CountingRaiser();
    Thunk t = new Thunk(body.entry());

    Fiber f1 = bareFiber();
    f1.pushInfo(Stop.frame(0, 0));
    RecordingHandler h1 = new RecordingHandler();
    if (!CatchFrame.push(f1, h1.self(), Abi.UNMASKED)) {
      check("raise-share: first catch push", false, "reserve failed");
      return;
    }
    f1.next = new EnterThunk(t).entry();
    int st1 = Dispatcher.run(f1);
    check("raise-share: first force raises to handler",
        st1 == Abi.DONE && h1.got == body.firstPayload && body.count == 1,
        "st=" + st1 + " got=" + h1.got + " count=" + body.count);
    check("raise-share: thunk updated, not reverted",
        t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());

    Fiber f2 = bareFiber();
    f2.pushInfo(Stop.frame(0, 0));
    RecordingHandler h2 = new RecordingHandler();
    if (!CatchFrame.push(f2, h2.self(), Abi.UNMASKED)) {
      check("raise-share: second catch push", false, "reserve failed");
      return;
    }
    f2.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(f2);
    check("raise-share: second force re-raises the same payload without re-running",
        st2 == Abi.DONE && body.count == 1 && h2.got == body.firstPayload,
        "st=" + st2 + " count=" + body.count + " same=" + (h2.got == body.firstPayload));
  }

  private static void waiterReRaises() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      CountingRaiser body = new CountingRaiser();
      Thunk t = new Thunk(body.entry());
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      if (!t.tryClaimForTest()) {
        check("raise-share: waiter claim", false, "claim failed");
        return;
      }
      RecordingHandler ownerHandler = new RecordingHandler();
      if (!CatchFrame.push(owner, ownerHandler.self(), Abi.UNMASKED)) {
        check("raise-share: owner catch push", false, "reserve failed");
        return;
      }
      t.installUpdateFrameForTest(owner);
      owner.next = body.entry();
      waiter.next = new EnterThunk(t).entry();
      boolean s1 = s.stepCapability(0);
      check("raise-share: waiter parks", s1 && waiter.blockedOn == t,
          "step=" + s1 + " blockedOn=" + waiter.blockedOn);
      boolean s2 = s.stepCapability(0);
      check("raise-share: owner caught", s2 && ownerHandler.got == body.firstPayload,
          "step=" + s2 + " got=" + ownerHandler.got);
      s.runUntilIdle();
      check("raise-share: waiter re-raises without evaluating",
          waiter.state == FiberState.DONE && waiter.raised != null && body.count == 1,
          "state=" + waiter.state + " raised=" + waiter.raised + " count=" + body.count);
      check("raise-share: waiter raised the same payload",
          waiter.raised != null && waiter.raised.payload() == body.firstPayload,
          "raised=" + waiter.raised);
      check("raise-share: thunk holds re-raise after waiter",
          t.stateAcquire() == Thunk.INDIRECTION,
          "state=" + t.stateAcquire());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** Thunk body: count the evaluation, then raise a fresh-payload exception. */
  private static final class CountingRaiser extends Code {
    private final Info self = Info.thunk(this, 0, "counting-raiser");
    int count;
    Object firstPayload;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      Object payload = new Object();
      if (firstPayload == null) {
        firstPayload = payload;
      }
      return f.raise(new HsException(HsException.USER, payload));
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

  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "rec-handler", 0, 0, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
