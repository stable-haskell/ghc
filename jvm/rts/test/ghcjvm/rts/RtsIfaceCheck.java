// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

/**
 * W0.7 RTS interface freeze checks. Each case pairs a planted failure with a
 * control that must pass. Driven from {@link SelfCheck} and as a standalone
 * main for the module gate.
 */
public final class RtsIfaceCheck {
  private RtsIfaceCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Callable from {@link SelfCheck}; returns failure count. */
  public static int run() {
    FAILURES.clear();
    stackSpi();
    parkRequiresResume();
    parkTokenIsEdge();
    blockerCancelLost();
    blockerCancelRemoved();
    blockerNotInterruptible();
    wakerMessageShape();
    reEnterEnter();
    dispatcherParkResumeAssert();
    fiberImplementsStack();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void stackSpi() {
    Fiber f = new Fiber(8, 64, false);
    Stack s = f;
    check("stack: reserve", s.reserve(2, 2), "reserve failed");
    s.pushW(7L);
    s.pushR("x");
    Info stop = Info.block(new Done(), 0, Abi.RETURN_POINT, "stop", 0, 0, 0, 0);
    s.pushInfo(stop);
    check("stack: depthWords", s.depthWords() == 1, "got " + s.depthWords());
    check("stack: depthRefs", s.depthRefs() == 2, "got " + s.depthRefs());
    check("stack: topInfo", s.topInfo() == stop, "top");
    check("stack: summary non-empty", !s.summary().isEmpty(), s.summary());
    check("stack: popR Info", s.popR() == stop, "info");
    check("stack: popR value", "x".equals(s.popR()), "ref");
    check("stack: popW", s.popW() == 7L, "word");
  }

  private static void parkRequiresResume() {
    Fiber f = new Fiber(8, 64, false);
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "res", f, 1L);
    StubBlocker b = new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.REMOVED);
    boolean threw = false;
    try {
      Fiber.park(f, b, edge);
    } catch (IllegalStateException e) {
      threw = e.getMessage() != null && e.getMessage().contains("ResumePoint");
    }
    check("park: refuses without f.next", threw, "expected IllegalStateException");

    // Canonical RC-2 miss shape: caller wait FUNCTION with non-null code in f.next.
    Code waitFn =
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            return Abi.BLOCK;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.FUNCTION, "caller-wait", 0, 0, 0, 0);
          }
        };
    f.next = waitFn.info(0);
    boolean refusedFunction = false;
    try {
      Fiber.park(f, b, edge);
    } catch (IllegalStateException e) {
      refusedFunction = e.getMessage() != null && e.getMessage().contains("ResumePoint");
    }
    check("park: refuses wait FUNCTION in f.next", refusedFunction, "expected IllegalStateException");

    f.next = ReEnter.frame();
    Object token = Fiber.park(f, b, edge);
    check("park: returns edge token", token == edge, "token");
    check("park: blockedOn is blocker", f.blockedOn == b, "blockedOn");
    check("park: waitToken is edge", f.waitToken == edge, "waitToken");
  }

  private static void parkTokenIsEdge() {
    Fiber f = new Fiber(8, 64, false);
    f.next = Info.reEnter();
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "t", f, 9L);
    Object token =
        Fiber.park(f, new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.REMOVED), edge);
    check("park: token identity is WaitEdge", token == edge && token == f.waitToken, "");
  }

  private static void blockerCancelLost() {
    AtomicReference<CancelResult> last = new AtomicReference<>();
    StubBlocker b =
        new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.LOST) {
          @Override
          public CancelResult cancel(Fiber fiber, Object token) {
            CancelResult r = super.cancel(fiber, token);
            last.set(r);
            return r;
          }
        };
    Fiber f = new Fiber(8, 64, false);
    f.next = ReEnter.frame();
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "m", f, 2L);
    Fiber.park(f, b, edge);
    f.clearBlockForAsync();
    check("cancel: LOST leaves blockedOn", f.blockedOn == b, "cleared");
    check("cancel: LOST leaves waitToken", f.waitToken == edge, "cleared token");
    check("cancel: LOST result observed", last.get() == CancelResult.LOST, "got " + last.get());
  }

  private static void blockerCancelRemoved() {
    StubBlocker b = new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.REMOVED);
    Fiber f = new Fiber(8, 64, false);
    f.next = ReEnter.frame();
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "rm", f, 7L);
    Fiber.park(f, b, edge);
    f.clearBlockForAsync();
    check("cancel: REMOVED clears blockedOn", f.blockedOn == null, "left " + f.blockedOn);
    check("cancel: REMOVED clears waitToken", f.waitToken == null, "left " + f.waitToken);
  }

  private static void blockerNotInterruptible() {
    StubBlocker b =
        new StubBlocker(Interruptibility.UNINTERRUPTIBLE, CancelResult.NOT_INTERRUPTIBLE);
    Fiber f = new Fiber(8, 64, false);
    f.next = ReEnter.frame();
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.NIO, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "n", f, 3L);
    Fiber.park(f, b, edge);
    f.clearBlockForAsync();
    check(
        "cancel: NOT_INTERRUPTIBLE leaves blockedOn",
        f.blockedOn == b && f.waitToken == edge,
        "cleared");
    check(
        "blocker: declares UNINTERRUPTIBLE",
        b.interruptibility() == Interruptibility.UNINTERRUPTIBLE,
        "");
  }

  private static void wakerMessageShape() {
    Fiber f = new Fiber(8, 64, false);
    List<Message> inbox = new ArrayList<>();
    Waker waker =
        (fiber, message) -> {
          if (message.target() != fiber) {
            throw new IllegalArgumentException("target mismatch");
          }
          inbox.add(message);
        };
    HsException ex = new HsException("async", null);
    waker.postToOwner(f, new MessageWakeup(f));
    waker.postToOwner(f, new MessageThrowTo(f, ex));
    waker.postToOwner(f, new MessageBlockedIndefinitely(f, ex));
    check("waker: FIFO three messages", inbox.size() == 3, "size " + inbox.size());
    check("waker: wakeup first", inbox.get(0) instanceof MessageWakeup, "");
    check("waker: throwTo second", inbox.get(1) instanceof MessageThrowTo, "");
    check("waker: blockedIndef third", inbox.get(2) instanceof MessageBlockedIndefinitely, "");
    check(
        "FiberState names",
        FiberState.RUNNING != null
            && FiberState.BLOCKED != null
            && FiberState.READY != null
            && FiberState.DONE != null,
        "");
  }

  private static void reEnterEnter() {
    Fiber f = new Fiber(8, 64, false);
    Con unit = Con.make(Info.constructor("()", 1, new byte[0]), new long[0], new Object[0]);
    f.r[0] = unit;
    f.next = ReEnter.frame();
    int status = f.next.code.run(f.next.label, f);
    check("ReEnter: returns ENTER", status == Abi.ENTER, "status " + status);
    check("ResumePoint: info is frame", new ReEnterProbe().info() == ReEnter.frame(), "");
    check("Info.reEnter alias", Info.reEnter() == ReEnter.frame(), "");
  }

  private static void dispatcherParkResumeAssert() {
    StubBlocker b = new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.REMOVED);

    Fiber bad = new Fiber(8, 64, true);
    WaitEdge badEdge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "x", bad, 4L);
    Code plant =
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            fiber.next = ReEnter.frame();
            Fiber.park(fiber, b, badEdge);
            // Plant: strip resume Info after park (illegal; WE-1 / RC-2).
            fiber.next = new Info(null, 0, Abi.FUNCTION, "no-code", 0, 0, 0, 0, 0, new byte[0]);
            return Abi.BLOCK;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.FUNCTION, "plant-bad-block", 0, 0, 0, 0);
          }
        };
    bad.next = plant.info(0);
    int planted = Dispatcher.run(bad);
    check(
        "dispatcher: checking faults BLOCK without resume after park",
        planted == Abi.FAULT
            && bad.faultMessage() != null
            && bad.faultMessage().contains("ResumePoint"),
        "status " + planted + " msg " + bad.faultMessage());

    Fiber good = new Fiber(8, 64, true);
    WaitEdge goodEdge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "y", good, 5L);
    Code ok =
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            fiber.next = ReEnter.frame();
            Fiber.park(fiber, b, goodEdge);
            return Abi.BLOCK;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.FUNCTION, "plant-ok-block", 0, 0, 0, 0);
          }
        };
    good.next = ok.info(0);
    int okStatus = Dispatcher.run(good);
    check("dispatcher: park+ReEnter returns BLOCK", okStatus == Abi.BLOCK, "status " + okStatus);

    // Canonical RC-2 miss: wait FUNCTION (non-null code) left in f.next after park.
    // Park legally with ReEnter, then restore the caller wait FUNCTION so checking
    // mode must FAULT — hasResumeNext must not treat Abi.FUNCTION as a ResumePoint.
    Fiber miss = new Fiber(8, 64, true);
    WaitEdge missEdge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "z", miss, 6L);
    Code waitLeft =
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            Info waitFunction = Info.block(this, 0, Abi.FUNCTION, "caller-wait", 0, 0, 0, 0);
            fiber.next = ReEnter.frame();
            Fiber.park(fiber, b, missEdge);
            fiber.next = waitFunction;
            return Abi.BLOCK;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.FUNCTION, "plant-function-miss", 0, 0, 0, 0);
          }
        };
    miss.next = waitLeft.info(0);
    int missStatus = Dispatcher.run(miss);
    check(
        "dispatcher: checking faults wait FUNCTION left after park (RC-2)",
        missStatus == Abi.FAULT
            && miss.faultMessage() != null
            && miss.faultMessage().contains("ResumePoint"),
        "status " + missStatus + " msg " + miss.faultMessage());
  }

  private static void fiberImplementsStack() {
    check("Fiber implements Stack", Stack.class.isAssignableFrom(Fiber.class), "");
    Dispatcher.drainOwnerInbox(new Fiber(8, 64, false));
    check("drainOwnerInbox: callable no-op", true, "");
  }

  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "done", 0, 0, 0, 0);
    }
  }

  private static class StubBlocker implements Blocker {
    private final Interruptibility interruptibility;
    private final CancelResult result;

    StubBlocker(Interruptibility interruptibility, CancelResult result) {
      this.interruptibility = interruptibility;
      this.result = result;
    }

    @Override
    public Interruptibility interruptibility() {
      return interruptibility;
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return result;
    }
  }

  /** Probe so ResumePoint is exercised without exposing ReEnter ctor. */
  private static final class ReEnterProbe implements ResumePoint {
    @Override
    public Info info() {
      return ReEnter.frame();
    }
  }
}
