// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * D-036 closing check (correct-protocol verdict, no production change).
 *
 * <p>Pinned native GHC (rev {@code 2c2ebfa8}, store {@code
 * /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source}) keeps black-hole
 * waits uninterruptible under mask: {@code rts/RaiseAsync.c:404-420} (the
 * {@code BlockedOnBlackHole} arm) defers via {@code blockedThrowTo} under
 * ANY {@code TSO_BLOCKEX} with the comment "BlockedOnBlackHole is not
 * interruptible", while the neighbouring {@code BlockedOnMVar} (lines
 * 390-401) and {@code BlockedOnSTM} (lines 422-430) arms defer only under
 * {@code TSO_BLOCKEX && !TSO_INTERRUPTIBLE}. Corroborated by {@code
 * rts/RaiseAsync.h:52-76}: {@code interruptible()} lists MVar/STM/MsgThrowTo/
 * Read/Write/Delay and returns 0 by default, so a black-hole wait is never
 * interruptible; and by {@code rts/include/rts/Constants.h:301-310}, where
 * {@code TSO_INTERRUPTIBLE} is documented for waits that block
 * "interruptibly (eg. with BlockedOnMVar)". {@code Thunk.interruptibility}
 * returning {@code UNINTERRUPTIBLE} (Thunk.java:276-277) is therefore the
 * native-faithful value; the D-036 fix direction (return {@code
 * INTERRUPTIBLE}) is contract-disputed and must not be applied.
 *
 * <p>Pins the native-faithful behavior without duplicating existing cases:
 * {@link ThrowToDeliveryCheck} already covers the MI hand-pin hold (TD-6
 * {@code blackHoleMiHold}), the unmasked black-hole raise ({@code
 * unmaskedBlackHoleRaise}), and MI delivery at an interruptible park ({@code
 * miRaisedAtInterruptiblePark}); {@code BlackholeRaiseShareCheck} covers
 * synchronous raise-share and waiter re-raise; {@code R5CorrAsyncMaskCheck}
 * covers mask application on unwind. This check adds the MU hold arm, the
 * MI-hold-then-unmask exactly-once deferred delivery, the parking safe-point
 * hold on a real park, and the mask-predicate unit pin (BH vs MVar
 * asymmetry) plus a no-stimulus control.
 */
public final class BlackholeInterruptCheck {
  private BlackholeInterruptCheck() {}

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
    contractPredicate();
    muHold();
    miHoldUnmaskDeliversOnce();
    parkingSafePointHold();
    noThrowToControl();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("blackhole-interrupt-cases " + passed);
  }

  /** Fresh claimed black hole: BLACKHOLE state, test-claimed, no owner. */
  private static Thunk claimedBlackhole() {
    Code body =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return Info.thunk(this, 0, "bh");
          }
        };
    Thunk th = new Thunk(Info.thunk(body, 0, "bh"));
    if (!th.tryClaimForTest()) {
      throw new IllegalStateException("test claim failed");
    }
    return th;
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : c.runq) {
          f.runQueueCap = -1;
        }
        c.runq.clear();
      }
    }
  }

  /**
   * Unit pin of the RaiseAsync.c:404-409 twin: a black-hole wait refuses
   * delivery under both masks, while an MVar wait under the same
   * MASKED_INTERRUPTIBLE mask allows it (the MVar/STM
   * BLOCKEX-and-uninterruptible-only arms, RaiseAsync.c:390-401/422-430).
   */
  private static void contractPredicate() {
    Thunk th = claimedBlackhole();
    check("D-036: Thunk.interruptibility is UNINTERRUPTIBLE",
        th.interruptibility() == Interruptibility.UNINTERRUPTIBLE,
        "got=" + th.interruptibility());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    synchronized (RtsLock.LOCK) {
      f.blockedOn = th;
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    check("D-036: BH wait refuses under MASKED_INTERRUPTIBLE",
        !AsyncHarness.maskAllows(f), "maskAllows=true");
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    check("D-036: BH wait refuses under MASKED_UNINTERRUPTIBLE",
        !AsyncHarness.maskAllows(f), "maskAllows=true");
    f.mask = Abi.UNMASKED;
    check("D-036: BH wait allows when UNMASKED (control)",
        AsyncHarness.maskAllows(f), "maskAllows=false");

    Scheduler s = new Scheduler(1);
    Fiber t = s.newFiber(0);
    clearRunq(s);
    t.mask = Abi.MASKED_INTERRUPTIBLE;
    MVar m = new MVar(s.trace);
    // Genuine park setup (RC-2 / INV-STACK-003): every real MVar park entry
    // requires a ResumePoint in f.next; Fiber.park faults loudly without one.
    // Same inline setup as MVarCheck's hand-off/taker-fifo takes, the mi-park
    // body in ThrowToDeliveryCheck, and FdWaitCheck.parkable.
    t.next = ContinueResume.frame();
    m.take(t);
    check("D-036: MVar wait parks (control setup)",
        t.blockedOn == m, "blockedOn=" + t.blockedOn);
    check("D-036: MVar wait allows under MASKED_INTERRUPTIBLE (control)",
        AsyncHarness.maskAllows(t), "maskAllows=false");
  }

  /** MU + black hole: sender blocks, request stays pending, waiter parked. */
  private static void muHold() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "bhmu-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      if (!CatchFrame.push(t, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
        check("D-036 BH-MU: catch push", false, "reserve failed");
        return;
      }
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_UNINTERRUPTIBLE;
      Thunk th = claimedBlackhole();
      synchronized (RtsLock.LOCK) {
        t.blockedOn = th;
        t.state = FiberState.BLOCKED;
      }
      String ack = s.throwTo(snd, t, new HsException(HsException.USER, "BH"));
      check("D-036 BH-MU: ack blocked", "blocked".equals(ack), "ack=" + ack);
      check("D-036 BH-MU: not raised",
          !saw.get() && t.raised == null && t.pendingAsyncCount() == 1,
          "saw=" + saw.get() + " raised=" + t.raised + " pending=" + t.pendingAsyncCount());
      check("D-036 BH-MU: still on thunk",
          t.blockedOn == th && t.state == FiberState.BLOCKED,
          "blockedOn=" + t.blockedOn + " state=" + t.state);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * MI hold, then unmask: the deferred request raises exactly once, the
   * sender is released at raise (TD-1), and the handler observes the thrown
   * payload exactly once.
   */
  private static void miHoldUnmaskDeliversOnce() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "bhmi-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      if (!CatchFrame.push(t, handler.self, Abi.MASKED_INTERRUPTIBLE)) {
        check("D-036 BH-MI: catch push", false, "reserve failed");
        return;
      }
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      Thunk th = claimedBlackhole();
      synchronized (RtsLock.LOCK) {
        t.blockedOn = th;
        t.state = FiberState.BLOCKED;
      }
      HsException ex = new HsException(HsException.USER, "BH");
      String ack = s.throwTo(snd, t, ex);
      check("D-036 BH-MI: ack blocked while masked", "blocked".equals(ack), "ack=" + ack);
      check("D-036 BH-MI: held pending",
          t.raised == null && t.pendingAsyncCount() == 1,
          "raised=" + t.raised + " pending=" + t.pendingAsyncCount());
      synchronized (RtsLock.LOCK) {
        t.mask = Abi.UNMASKED;
      }
      int st = t.asyncHarness.tryDeliver(t, "bh-unmask");
      AsyncReq got = t.asyncHarness.lastRaised();
      check("D-036 BH-MI: unmask raises",
          st == Abi.RAISE && t.raised == ex,
          "st=" + st + " raised=" + t.raised);
      check("D-036 BH-MI: exactly one claim, pending drained",
          got != null && got.state() == AsyncReq.State.RAISED
              && t.raised == got.exception && t.pendingAsyncCount() == 0,
          "got=" + got + " pending=" + t.pendingAsyncCount());
      check("D-036 BH-MI: sender released at raise",
          snd.blockedOn == null, "blockedOn=" + snd.blockedOn);
      int run = Dispatcher.run(t);
      check("D-036 BH-MI: handler observed the payload exactly once",
          run == Abi.DONE && handler.runs.get() == 1 && "BH".equals(handler.got),
          "run=" + run + " runs=" + handler.runs.get() + " got=" + handler.got);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Real park under MI with a pending request: the block-wait safe point
   * (Dispatcher BLOCK arm, the parking-time twin of blockedThrowTo) holds
   * instead of raising; the request is preserved, not dropped.
   */
  private static void parkingSafePointHold() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "bhpark-h", 0, 0, 0, 0);
      Fiber waiter = s.newFiber(0);
      if (!CatchFrame.push(waiter, handler.self, Abi.MASKED_INTERRUPTIBLE)) {
        check("D-036 BH-park: catch push", false, "reserve failed");
        return;
      }
      clearRunq(s);
      waiter.mask = Abi.MASKED_INTERRUPTIBLE;
      Thunk th = claimedBlackhole();
      waiter.asyncHarness.throwTo(waiter, new HsException(HsException.USER, "BH"), "bh-park");
      waiter.next = new EnterThunk(th).entry();
      int st = Dispatcher.run(waiter);
      check("D-036 BH-park: waiter stays BLOCKED on the hole",
          st == Abi.BLOCK && waiter.blockedOn == th && waiter.state == FiberState.BLOCKED,
          "st=" + st + " blockedOn=" + waiter.blockedOn + " state=" + waiter.state);
      check("D-036 BH-park: pending preserved, nothing raised",
          waiter.raised == null && !saw.get() && waiter.pendingAsyncCount() == 1,
          "raised=" + waiter.raised + " saw=" + saw.get()
              + " pending=" + waiter.pendingAsyncCount());
      check("D-036 BH-park: real park link installed",
          waiter.waitToken != null, "waitToken=null");
    } finally {
      s.unbindCarrier(0);
    }
  }

  /** No stimulus: a masked black-hole wait stays parked with no request. */
  private static void noThrowToControl() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicBoolean saw = new AtomicBoolean();
      TakesException handler = new TakesException(saw);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "bhctl-h", 0, 0, 0, 0);
      Fiber t = s.newFiber(0);
      if (!CatchFrame.push(t, handler.self, Abi.MASKED_INTERRUPTIBLE)) {
        check("D-036 BH-control: catch push", false, "reserve failed");
        return;
      }
      clearRunq(s);
      t.mask = Abi.MASKED_INTERRUPTIBLE;
      Thunk th = claimedBlackhole();
      synchronized (RtsLock.LOCK) {
        t.blockedOn = th;
        t.state = FiberState.BLOCKED;
      }
      for (int i = 0; i < 8; i++) {
        s.stepCapability(0);
      }
      check("D-036 BH-control: still parked with no throwTo",
          t.blockedOn == th && t.state == FiberState.BLOCKED,
          "blockedOn=" + t.blockedOn + " state=" + t.state);
      check("D-036 BH-control: no raise, no pending",
          t.raised == null && !saw.get() && t.pendingAsyncCount() == 0,
          "raised=" + t.raised + " saw=" + saw.get() + " pending=" + t.pendingAsyncCount());
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static final class TakesException extends Code {
    final AtomicBoolean saw;
    Info self;

    TakesException(AtomicBoolean saw) {
      this.saw = saw;
    }

    @Override
    public int run(int label, Fiber f) {
      // USER catch# delivers payload(), not the HsException wrapper.
      saw.set(!(f.r[0] instanceof HsException));
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class CountingHandler extends Code {
    final AtomicInteger runs = new AtomicInteger();
    Object got;
    Info self;

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      // USER catch# delivers the thrown value. A wrapper is not that value.
      got = f.r[0];
      return Abi.DONE;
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
