// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W1.7-R3 W7-2: a thunk interrupted by an async exception is packaged as an
 * {@link ApStack}; re-forcing it must resume the computation and update the
 * thunk — never fault {@code "ApStack entered twice"} on a second force.
 *
 * <p>GHC ({@code stg_AP_STACK} entry) pushes an update frame when entering a
 * suspended stack, so both the outer and the inner updatee end up
 * indirecting to their values. Uses only pre-existing RTS APIs so it
 * compiles against the base (red there) and the tip (green).
 */
public final class BlackholeApStackReentryCheck {
  private BlackholeApStackReentryCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static Con value;
  private static Thunk t1;
  private static Thunk t2;
  private static KCont k;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    Scheduler s = new Scheduler(1);
    try {
      packageInterrupt(s);
      outerOnce(s);
      outerTwiceSameFiber(s);
      innerAfterOuter(s);
      bothUpdated();
      selfReentryLoop();
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; Dispatcher-only path like the BH-6 check.
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("blackhole-apstack-reentry-cases " + passed);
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

  private static Con con99() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {99}, new Object[0]);
  }

  /** BH-6 setup: catch, UPD T2, K, UPD T1, then async delivery packages two ApStacks. */
  private static void packageInterrupt(Scheduler s) {
    value = con42();
    ConstBody innerBody = new ConstBody(value);
    t1 = new Thunk(innerBody.entry());
    t2 = new Thunk(new ConstBody(con99()).entry());
    if (!t1.tryClaimForTest() || !t2.tryClaimForTest()) {
      check("apstack-reentry: claim", false, "claim failed");
      return;
    }
    Fiber f = newUnqueued(s);
    f.mask = Abi.UNMASKED;
    TakesException handler = new TakesException();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    t2.installUpdateFrameForTest(f);
    k = new KCont(value);
    if (!f.reserve(0, 1)) {
      check("apstack-reentry: K reserve", false, String.valueOf(f.faultMessage()));
      return;
    }
    f.pushInfo(k.entry());
    t1.installUpdateFrameForTest(f);
    f.next = innerBody.entry();
    f.asyncHarness.throwTo(f, new HsException(HsException.USER, "w7-2"), "w7-2");
    int st = Dispatcher.run(f);
    boolean packaged = t1.stateAcquire() == Thunk.INDIRECTION
        && t1.payload() instanceof ApStack
        && t2.stateAcquire() == Thunk.INDIRECTION
        && t2.payload() instanceof ApStack;
    check("apstack-reentry: async packages two ApStacks", packaged && handler.saw && st == Abi.DONE,
        "st=" + st + " saw=" + handler.saw + " t1=" + t1.stateAcquire() + "/" + t1.payload()
            + " t2=" + t2.stateAcquire() + "/" + t2.payload());
  }

  private static Fiber outerFiber;

  private static void outerOnce(Scheduler s) {
    if (t2 == null) {
      check("apstack-reentry: re-force outer", false, "no package phase");
      return;
    }
    outerFiber = newUnqueued(s);
    outerFiber.next = new EnterThunk(t2).entry();
    int st = Dispatcher.run(outerFiber);
    check("apstack-reentry: re-forcing outer re-enters inner",
        st == Abi.DONE && k.sawValue && outerFiber.r[0] == value,
        "st=" + st + " kSaw=" + k.sawValue + " r0=" + outerFiber.r[0]
            + " fault=" + outerFiber.faultMessage());
  }

  private static void outerTwiceSameFiber(Scheduler s) {
    if (outerFiber == null) {
      check("apstack-reentry: same-fiber second force", false, "no outer force");
      return;
    }
    // The first run consumed the Stop frame (Stop pops itself); restore the
    // bottom-of-stack invariant before re-running the same fiber.
    if (!outerFiber.reserve(0, 1)) {
      check("apstack-reentry: same-fiber second force shares the value",
          false, "reserve failed: " + outerFiber.faultMessage());
      return;
    }
    outerFiber.pushInfo(Stop.frame(0, 0));
    outerFiber.next = new EnterThunk(t2).entry();
    int st = Dispatcher.run(outerFiber);
    check("apstack-reentry: same-fiber second force shares the value",
        st == Abi.DONE && outerFiber.r[0] == value,
        "st=" + st + " r0=" + outerFiber.r[0] + " fault=" + outerFiber.faultMessage());
  }

  private static void innerAfterOuter(Scheduler s) {
    if (t1 == null) {
      check("apstack-reentry: force inner after outer", false, "no package phase");
      return;
    }
    Fiber h = newUnqueued(s);
    h.next = new EnterThunk(t1).entry();
    int st = Dispatcher.run(h);
    check("apstack-reentry: inner forced directly after outer shares the value",
        st == Abi.DONE && h.r[0] == value,
        "st=" + st + " r0=" + h.r[0] + " fault=" + h.faultMessage());
  }

  private static void bothUpdated() {
    if (t1 == null || t2 == null) {
      check("apstack-reentry: both updated", false, "no package phase");
      return;
    }
    check("apstack-reentry: both updatees indirect to the value",
        t1.stateAcquire() == Thunk.INDIRECTION && t1.payload() == value
            && t2.stateAcquire() == Thunk.INDIRECTION && t2.payload() == value,
        "t1=" + t1.stateAcquire() + "/" + t1.payload() + " t2=" + t2.stateAcquire() + "/" + t2.payload());
  }

  /**
   * R3F-2: an ApStack that re-enters its own thunk raises {@code <<loop>>}
   * (reviewer {@code R3FixLoopProbe} shape). The suspended frame is
   * {@code EnterUpdatee(t)} for the thunk itself: entering it claims the
   * thunk (R3-4, owner is this fiber), restores the frame, and the re-entry
   * meets its own black hole, so NonTermination reaches the handler. Red
   * under mutant {@code noapowner} (lost owner parks: BLOCK, BLACKHOLE).
   */
  private static void selfReentryLoop() {
    Con val = con42();
    Thunk t = new Thunk(new ConstBody(val).entry());
    ApStack ap = new ApStack(List.of(
        new ApStack.FrameSnap(Thunk.enterUpdateeFrame(), new long[0], new Object[] {t})));
    if (!t.tryClaimForTest()) {
      check("apstack-reentry: self-loop claim", false, "claim failed");
      return;
    }
    t.publishApStack(ap);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      check("apstack-reentry: self-loop catch push", false, "reserve failed");
      return;
    }
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("apstack-reentry: self-re-entering ApStack raises NonTermination",
        st == Abi.DONE && h.got == RtsExceptions.nonTermination(),
        "st=" + st + " got=" + h.got + " fault=" + f.faultMessage());
    check("apstack-reentry: self-loop updatee holds the re-raise",
        t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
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

  private static final class TakesException extends Code {
    Info self;
    boolean saw;

    @Override
    public int run(int label, Fiber f) {
      saw = !(f.r[0] instanceof HsException);
      return Abi.DONE;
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

  private static final class KCont extends Code {
    private final Con expect;
    private final Info self;
    boolean sawValue;
    Object got;

    KCont(Con expect) {
      this.expect = expect;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "kcont", 0, 1, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      sawValue = got == expect;
      if (!sawValue) {
        return f.fault("K got non-value r0=" + got);
      }
      f.popR();
      f.r[0] = expect;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
