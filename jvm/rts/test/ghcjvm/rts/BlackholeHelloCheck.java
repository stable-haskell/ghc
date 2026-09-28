// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * W1.7 Hello-scope black-hole checks (BH-1 fault/catch revert, BH-2 no clobber,
 * BH-6 nested async re-enter, scheduler shared-thunk). Failing-first on
 * {@code aa2f6892}. Registered fibers only ({@link Scheduler#newFiber}).
 */
public final class BlackholeHelloCheck {
  private BlackholeHelloCheck() {}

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
    bh1FaultRevertsAndWakes();
    bh1CatchRevertsAndWakes();
    bh2PublishPreservesDeliveredR0();
    bh2RevertPreservesDeliveredR0();
    bh6NestedReentersInner();
    helloSharedThunkViaScheduler();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("blackhole-hello-cases " + passed);
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  private static Con con99() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {99}, new Object[0]);
  }

  private static Fiber newUnqueued(Scheduler s) {
    Fiber f = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(f);
    }
    f.yieldToScheduler = false;
    return f;
  }

  private static void bh1FaultRevertsAndWakes() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      if (!t.tryClaimForTest()) {
        check("BH-1 fault: claim", false, "claim failed");
        return;
      }
      t.installUpdateFrameForTest(owner);
      owner.next = new FaultBody("bh1-boom").entry();
      waiter.next = new EnterThunk(t).entry();
      boolean s1 = s.stepCapability(0);
      check("BH-1 fault: waiter parks", s1 && waiter.blockedOn == t,
          "step=" + s1 + " blockedOn=" + waiter.blockedOn);
      boolean s2 = s.stepCapability(0);
      boolean reverted = t.stateAcquire() == Thunk.UNEVALUATED;
      boolean woken = waiter.blockedOn == null;
      check("BH-1 fault: owner fault reverts and wakes", s2 && reverted && woken,
          "step=" + s2 + " state=" + t.stateAcquire() + " blockedOn=" + waiter.blockedOn);
      s.runUntilIdle();
      check("BH-1 fault: waiter completes with shared value",
          waiter.state == FiberState.DONE && waiter.r[0] == value,
          "state=" + waiter.state + " r0=" + waiter.r[0]);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void bh1CatchRevertsAndWakes() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      if (!t.tryClaimForTest()) {
        check("BH-1 catch: claim", false, "claim failed");
        return;
      }
      t.installUpdateFrameForTest(owner);
      owner.next = new ThrowBody().entry();
      waiter.next = new EnterThunk(t).entry();
      boolean s1 = s.stepCapability(0);
      check("BH-1 catch: waiter parks", s1 && waiter.blockedOn == t,
          "step=" + s1 + " blockedOn=" + waiter.blockedOn);
      boolean s2 = s.stepCapability(0);
      boolean reverted = t.stateAcquire() == Thunk.UNEVALUATED;
      boolean woken = waiter.blockedOn == null;
      check("BH-1 catch: exception reverts and wakes", s2 && reverted && woken,
          "step=" + s2 + " state=" + t.stateAcquire() + " blockedOn=" + waiter.blockedOn
              + " exit=" + s.exitStatus());
      s.runUntilIdle();
      check("BH-1 catch: waiter completes with shared value",
          waiter.state == FiberState.DONE && waiter.r[0] == value,
          "state=" + waiter.state + " r0=" + waiter.r[0]);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void bh2PublishPreservesDeliveredR0() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Con handlerValue = con99();
      Thunk t = new Thunk(new ConstBody(value).entry());
      if (!t.tryClaimForTest()) {
        check("BH-2 publish: claim", false, "claim failed");
        return;
      }
      Fiber waiter = newUnqueued(s);
      waiter.next = new EnterThunk(t).entry();
      int st = Dispatcher.run(waiter);
      if (!(st == Abi.BLOCK && waiter.blockedOn == t)) {
        check("BH-2 publish: waiter parks", false, "st=" + st + " blockedOn=" + waiter.blockedOn);
        return;
      }
      check("BH-2 publish: waiter parks", true, "");
      waiter.blockedOn = null;
      waiter.r[0] = handlerValue;
      t.publish(value);
      check("BH-2 publish: no foreign r0 clobber", waiter.r[0] == handlerValue,
          "r0=" + waiter.r[0]);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void bh2RevertPreservesDeliveredR0() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con handlerValue = con99();
      Thunk t = new Thunk(new ConstBody(con42()).entry());
      if (!t.tryClaimForTest()) {
        check("BH-2 revert: claim", false, "claim failed");
        return;
      }
      Fiber waiter = newUnqueued(s);
      waiter.next = new EnterThunk(t).entry();
      int st = Dispatcher.run(waiter);
      if (!(st == Abi.BLOCK && waiter.blockedOn == t)) {
        check("BH-2 revert: waiter parks", false, "st=" + st + " blockedOn=" + waiter.blockedOn);
        return;
      }
      check("BH-2 revert: waiter parks", true, "");
      waiter.blockedOn = null;
      waiter.r[0] = handlerValue;
      t.revertBlackhole();
      check("BH-2 revert: no foreign r0 clobber", waiter.r[0] == handlerValue,
          "r0=" + waiter.r[0]);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void bh6NestedReentersInner() {
    Scheduler s = new Scheduler(1);
    try {
      Con value = con42();
      ConstBody innerBody = new ConstBody(value);
      Thunk t1 = new Thunk(innerBody.entry());
      Thunk t2 = new Thunk(new ConstBody(con99()).entry());
      if (!t1.tryClaimForTest() || !t2.tryClaimForTest()) {
        check("BH-6 nested: claim", false, "claim failed");
        return;
      }
      Fiber f = newUnqueued(s);
      f.mask = Abi.UNMASKED;
      TakesException handler = new TakesException();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
      CatchFrame.push(f, handler.self, Abi.UNMASKED);
      t2.installUpdateFrameForTest(f);
      KCont k = new KCont(value);
      if (!f.reserve(0, 1)) {
        check("BH-6 nested: K reserve", false, String.valueOf(f.faultMessage()));
        return;
      }
      f.pushInfo(k.entry());
      t1.installUpdateFrameForTest(f);
      f.next = innerBody.entry();
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, "bh6"), "bh6");
      int st = Dispatcher.run(f);
      boolean packaged = t1.stateAcquire() == Thunk.INDIRECTION
          && t1.payload() instanceof ApStack
          && t2.stateAcquire() == Thunk.INDIRECTION
          && t2.payload() instanceof ApStack;
      check("BH-6 nested: async packages two ApStacks", packaged && handler.saw && st == Abi.DONE,
          "st=" + st + " saw=" + handler.saw + " t1=" + t1.stateAcquire() + "/" + t1.payload()
              + " t2=" + t2.stateAcquire() + "/" + t2.payload());
      Fiber g = newUnqueued(s);
      g.next = new EnterThunk(t2).entry();
      int st2 = Dispatcher.run(g);
      check("BH-6 nested: re-forcing outer re-enters inner",
          st2 == Abi.DONE && k.sawValue && g.r[0] == value,
          "st=" + st2 + " kSaw=" + k.sawValue + " kGot=" + k.got + " r0=" + g.r[0]
              + " fault=" + g.faultMessage());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; newUnqueued path uses Dispatcher only.
      }
    }
  }

  private static void helloSharedThunkViaScheduler() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con42();
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      if (!t.tryClaimForTest()) {
        check("hello-share: claim", false, "claim failed");
        return;
      }
      t.installUpdateFrameForTest(owner);
      owner.next = t.info;
      waiter.next = new EnterThunk(t).entry();
      s.runUntilIdle();
      check("hello-share: owner publishes", t.stateAcquire() == Thunk.INDIRECTION
          && owner.state == FiberState.DONE && owner.r[0] == value,
          "state=" + t.stateAcquire() + " owner=" + owner.state + " r0=" + owner.r[0]);
      check("hello-share: waiter obtains shared indirectee",
          waiter.state == FiberState.DONE && waiter.r[0] == value,
          "state=" + waiter.state + " r0=" + waiter.r[0] + " blockedOn=" + waiter.blockedOn);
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

  private static final class FaultBody extends Code {
    private final Info self;
    private final String msg;

    FaultBody(String msg) {
      this.msg = msg;
      this.self = Info.block(this, 0, Abi.FUNCTION, "fault-body", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault(msg);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ThrowBody extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "throw-body", 0, 0, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new RuntimeException("bh1-catch-boom");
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
