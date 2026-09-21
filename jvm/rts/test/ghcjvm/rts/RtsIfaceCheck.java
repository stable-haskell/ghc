// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.TreeSet;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * W0.7 RTS interface freeze checks. Planted failures pair with controls that
 * must pass. Single-threaded shape and dispatcher-path checks only — no
 * concurrency or FIFO ordering property is evidenced here (Goal 0023).
 *
 * <p>Driven from {@link SelfCheck} and as a standalone main for the module gate.
 */
public final class RtsIfaceCheck {
  private RtsIfaceCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /**
   * Mechanical pin of the frozen SPI method descriptors (F7-10). Bump
   * deliberately when the W0.7 surface changes.
   */
  static final String IFACE_INVENTORY_PIN =
      "Blocker.cancel(ghcjvm.rts.Fiber,java.lang.Object)=ghcjvm.rts.CancelResult;"
          + "Blocker.interruptibility()=ghcjvm.rts.Interruptibility;"
          + "Blocker.link(ghcjvm.rts.Fiber,ghcjvm.rts.WaitEdge)=void;"
          + "CancelResult.values=[REMOVED, LOST, NOT_INTERRUPTIBLE];"
          + "FiberState.values=[RUNNING, BLOCKED, READY, DONE];"
          + "Interruptibility.values=[UNINTERRUPTIBLE, INTERRUPTIBLE, DEFERRED_TO_CALL_RETURN];"
          + "Message.permits=[MessageBlackHoleWake, MessageBlockedIndefinitely, MessageHandOffComplete,"
          + " MessageShutdown, MessageThrowTo, MessageWakeup];"
          + "ResumePoint.info()=ghcjvm.rts.Info;"
          + "Stack.depthRefs()=int;Stack.depthWords()=int;Stack.popR()=java.lang.Object;"
          + "Stack.popW()=long;Stack.pushInfo(ghcjvm.rts.Info)=void;Stack.pushR(java.lang.Object)=void;"
          + "Stack.pushW(long)=void;Stack.reserve(int,int)=boolean;Stack.summary()=java.lang.String;"
          + "Stack.topInfo()=ghcjvm.rts.Info;"
          + "WaitEdge.Kind.values=[STM_RETRY, TIMER, NIO, BOUND_PARK, STABLE_PTR, MVAR, BLACK_HOLE, THROWTO_SENDER];"
          + "Waker.postToOwner(ghcjvm.rts.Fiber,ghcjvm.rts.Message)=void;";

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
    parkLinksAndTransitions();
    parkTokenIsEdge();
    blockerCancelLost();
    blockerCancelRemoved();
    blockerNotInterruptible();
    wakerMessageShape();
    reEnterEnter();
    reEnterThroughDispatcherChecking();
    dispatcherParkResumeAssert();
    cancelResultThreeWay();
    ifaceInventoryPin();
    drainCapabilityInbox();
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

  private static void parkLinksAndTransitions() {
    Fiber f = new Fiber(8, 64, false);
    f.next = ReEnter.frame();
    AtomicBoolean linked = new AtomicBoolean(false);
    StubBlocker b =
        new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.REMOVED) {
          @Override
          public void link(Fiber fiber, WaitEdge edge) {
            linked.set(true);
            super.link(fiber, edge);
          }
        };
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "link", f, 11L);
    check("park: state RUNNING before", f.state == FiberState.RUNNING, "got " + f.state);
    Fiber.park(f, b, edge);
    check("park: links via Blocker.link", linked.get(), "not linked");
    check("park: state BLOCKED after", f.state == FiberState.BLOCKED, "got " + f.state);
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
    CancelResult got = f.clearBlockForAsync();
    check("cancel: LOST leaves blockedOn", f.blockedOn == b, "cleared");
    check("cancel: LOST leaves waitToken", f.waitToken == edge, "cleared token");
    check("cancel: LOST result observed", last.get() == CancelResult.LOST && got == CancelResult.LOST, "got " + last.get());
    check("cancel: LOST leaves state BLOCKED", f.state == FiberState.BLOCKED, "got " + f.state);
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
    check("cancel: REMOVED state READY", f.state == FiberState.READY, "got " + f.state);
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
    Fiber sender = new Fiber(8, 64, false);
    List<Message> inbox = new ArrayList<>();
    Waker waker =
        (fiber, message) -> {
          if (message.target() != fiber) {
            throw new IllegalArgumentException("target mismatch");
          }
          inbox.add(message);
        };
    HsException ex = new HsException("async", null);
    Object token = new Object();
    waker.postToOwner(f, new MessageWakeup(f, token));
    waker.postToOwner(f, new MessageThrowTo(f, sender, ex, true));
    waker.postToOwner(f, new MessageHandOffComplete(f, token, Integer.valueOf(0)));
    waker.postToOwner(f, new MessageBlackHoleWake(f, token));
    waker.postToOwner(f, new MessageBlockedIndefinitely(f, ex));
    waker.postToOwner(f, new MessageShutdown(f));
    check("waker: six message variants accepted", inbox.size() == 6, "size " + inbox.size());
    check("waker: wakeup has token", ((MessageWakeup) inbox.get(0)).token() == token, "");
    check("waker: throwTo has sender", ((MessageThrowTo) inbox.get(1)).sender() == sender, "");
    check("waker: throwTo maskAware", ((MessageThrowTo) inbox.get(1)).maskAware(), "");
    check("waker: handOffComplete", inbox.get(2) instanceof MessageHandOffComplete, "");
    check("waker: blackHoleWake", inbox.get(3) instanceof MessageBlackHoleWake, "");
    check("waker: blockedIndef", inbox.get(4) instanceof MessageBlockedIndefinitely, "");
    check("waker: shutdown", inbox.get(5) instanceof MessageShutdown, "");
    check(
        "WaitEdge.Kind BLACK_HOLE/THROWTO_SENDER",
        WaitEdge.Kind.BLACK_HOLE != null && WaitEdge.Kind.THROWTO_SENDER != null,
        "");
    boolean mismatch = false;
    try {
      waker.postToOwner(f, new MessageWakeup(sender, token));
    } catch (IllegalArgumentException e) {
      mismatch = true;
    }
    check("waker: postToOwner rejects target mismatch", mismatch, "accepted foreign target");
  }

  private static void reEnterEnter() {
    Fiber f = new Fiber(8, 64, false);
    Con unit = Con.make(Info.constructor("()", 1, new byte[0]), new long[0], new Object[0]);
    f.r[0] = unit;
    f.next = ReEnter.frame();
    int status = f.next.code.run(f.next.label, f);
    check("ReEnter: returns ENTER", status == Abi.ENTER, "status " + status);
    check("ReEnter: refArgs is 1", ReEnter.frame().refArgs == 1, "got " + ReEnter.frame().refArgs);
    check("Info.reEnter alias", Info.reEnter() == ReEnter.frame(), "");
  }

  /** F7-3: resume through Dispatcher.run in checking mode must accept r[0]. */
  private static void reEnterThroughDispatcherChecking() {
    Con unit = Con.make(Info.constructor("()", 1, new byte[0]), new long[0], new Object[0]);
    // Continuation after ENTER of the wait target: accepts the result in r[0].
    Code accept =
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            fiber.takeR(0);
            return Abi.DONE;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.RETURN_POINT, "accept-result", 0, 1, 0, 0);
          }
        };
    Info cont = accept.info(0);

    Fiber good = new Fiber(8, 64, true);
    good.pushInfo(cont);
    good.r[0] = unit;
    good.next = ReEnter.frame();
    int okStatus = Dispatcher.run(good);
    check(
        "ReEnter: Dispatcher.run checking resumes r[0] to DONE",
        okStatus == Abi.DONE,
        "status " + okStatus + " fault " + good.faultMessage());

    Fiber stale = new Fiber(8, 64, true);
    stale.pushInfo(cont);
    stale.r[0] = unit;
    stale.r[1] = "stale";
    stale.next = ReEnter.frame();
    int badStatus = Dispatcher.run(stale);
    check(
        "ReEnter: Dispatcher.run checking faults stale r[1]",
        badStatus == Abi.FAULT
            && stale.faultMessage() != null
            && stale.faultMessage().contains("reference register 1"),
        "status " + badStatus + " msg " + stale.faultMessage());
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

    // F7-1 REAL plant: FUNCTION Info (non-null code) left in f.next must fault.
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

  /**
   * F7-4: three-way CancelResult through Dispatcher.run with controlled
   * interleaving (park → enqueue → resume safe-point poll).
   */
  private static void cancelResultThreeWay() {
    HsException ex = new HsException("async-f7-4", null);

    // REMOVED (won): raise now; wait cleared.
    {
      AtomicInteger cancels = new AtomicInteger();
      StubBlocker b =
          new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.REMOVED) {
            @Override
            public CancelResult cancel(Fiber fiber, Object token) {
              cancels.incrementAndGet();
              return super.cancel(fiber, token);
            }
          };
      Fiber f = new Fiber(8, 64, false);
      f.asyncHarness = new AsyncHarness();
      WaitEdge edge =
          new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "won", f, 20L);
      f.next =
          Info.block(
              new Code() {
                @Override
                public int run(int label, Fiber fiber) {
                  fiber.next = ReEnter.frame();
                  Fiber.park(fiber, b, edge);
                  return Abi.BLOCK;
                }

                @Override
                public Info info(int label) {
                  return Info.block(this, 0, Abi.FUNCTION, "won-park", 0, 0, 0, 0);
                }
              },
              0,
              Abi.FUNCTION,
              "won-park",
              0,
              0,
              0,
              0);
      int parkStatus = Dispatcher.run(f);
      check("cancel3: REMOVED park returns BLOCK", parkStatus == Abi.BLOCK, "status " + parkStatus);
      f.asyncHarness.throwTo(f, ex, "won-test");
      f.next = Info.block(new Done(), 0, Abi.FUNCTION, "won-done", 0, 0, 0, 0);
      int resume = Dispatcher.run(f);
      check("cancel3: REMOVED raises now", f.raised == ex || f.deliveringAsync || resume == Abi.RAISE,
          "status " + resume + " raised=" + f.raised);
      check("cancel3: REMOVED clears blockedOn", f.blockedOn == null, "left " + f.blockedOn);
      check("cancel3: REMOVED cancels once", cancels.get() == 1, "cancels=" + cancels.get());
      check(
          "cancel3: REMOVED no deferred pending",
          f.deferredAsync == null && f.pendingAsyncCount() == 0,
          "pending=" + f.pendingAsyncCount() + " deferred=" + f.deferredAsync);
    }

    // LOST: wait not undone; raise deferred to next safe point.
    {
      AtomicInteger cancels = new AtomicInteger();
      StubBlocker b =
          new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.LOST) {
            @Override
            public CancelResult cancel(Fiber fiber, Object token) {
              cancels.incrementAndGet();
              return super.cancel(fiber, token);
            }
          };
      Fiber f = new Fiber(8, 64, false);
      f.asyncHarness = new AsyncHarness();
      WaitEdge edge =
          new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "lost", f, 21L);
      f.next =
          Info.block(
              new Code() {
                @Override
                public int run(int label, Fiber fiber) {
                  fiber.next = ReEnter.frame();
                  Fiber.park(fiber, b, edge);
                  return Abi.BLOCK;
                }

                @Override
                public Info info(int label) {
                  return Info.block(this, 0, Abi.FUNCTION, "lost-park", 0, 0, 0, 0);
                }
              },
              0,
              Abi.FUNCTION,
              "lost-park",
              0,
              0,
              0,
              0);
      int parkStatus = Dispatcher.run(f);
      check("cancel3: LOST park returns BLOCK", parkStatus == Abi.BLOCK, "status " + parkStatus);
      f.asyncHarness.throwTo(f, ex, "lost-test");
      // First resume safe point: cancel returns LOST → defer, then DONE body runs.
      f.next = Info.block(new Done(), 0, Abi.FUNCTION, "lost-first", 0, 0, 0, 0);
      int first = Dispatcher.run(f);
      check("cancel3: LOST first safe-point does not raise", f.raised == null, "raised early status=" + first);
      check("cancel3: LOST leaves blockedOn", f.blockedOn == b, "cleared");
      check("cancel3: LOST defers request", f.deferredAsync != null, "deferred null");
      check("cancel3: LOST pending empty after defer", f.pendingAsyncCount() == 0, "pending left");
      check("cancel3: LOST cancel once so far", cancels.get() == 1, "cancels=" + cancels.get());
      // Second safe point: deferred raises without re-cancel.
      f.next = Info.block(new Done(), 0, Abi.FUNCTION, "lost-second", 0, 0, 0, 0);
      int second = Dispatcher.run(f);
      check(
          "cancel3: LOST raises on next safe point",
          f.raised == ex && f.deferredAsync == null,
          "status " + second + " raised=" + f.raised);
      check("cancel3: LOST still linked after defer delivery", f.blockedOn == b, "cleared on defer raise");
      check("cancel3: LOST does not cancel again", cancels.get() == 1, "cancels=" + cancels.get());
    }

    // NOT_INTERRUPTIBLE: leave request pending; no unwind.
    {
      AtomicInteger cancels = new AtomicInteger();
      StubBlocker b =
          new StubBlocker(Interruptibility.UNINTERRUPTIBLE, CancelResult.NOT_INTERRUPTIBLE) {
            @Override
            public CancelResult cancel(Fiber fiber, Object token) {
              cancels.incrementAndGet();
              return super.cancel(fiber, token);
            }
          };
      Fiber f = new Fiber(8, 64, false);
      f.asyncHarness = new AsyncHarness();
      WaitEdge edge =
          new WaitEdge(WaitEdge.Kind.NIO, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "ni", f, 22L);
      f.next =
          Info.block(
              new Code() {
                @Override
                public int run(int label, Fiber fiber) {
                  fiber.next = ReEnter.frame();
                  Fiber.park(fiber, b, edge);
                  return Abi.BLOCK;
                }

                @Override
                public Info info(int label) {
                  return Info.block(this, 0, Abi.FUNCTION, "ni-park", 0, 0, 0, 0);
                }
              },
              0,
              Abi.FUNCTION,
              "ni-park",
              0,
              0,
              0,
              0);
      int parkStatus = Dispatcher.run(f);
      check("cancel3: NOT_INTERRUPTIBLE park BLOCK", parkStatus == Abi.BLOCK, "status " + parkStatus);
      f.asyncHarness.throwTo(f, ex, "ni-test");
      f.next = Info.block(new Done(), 0, Abi.FUNCTION, "ni-done", 0, 0, 0, 0);
      int resume = Dispatcher.run(f);
      check("cancel3: NOT_INTERRUPTIBLE returns without raise", resume == Abi.DONE, "status " + resume);
      check("cancel3: NOT_INTERRUPTIBLE leaves blockedOn", f.blockedOn == b, "cleared");
      check("cancel3: NOT_INTERRUPTIBLE leaves pending", f.pendingAsyncCount() == 1, "pending=" + f.pendingAsyncCount());
      check("cancel3: NOT_INTERRUPTIBLE no deferred", f.deferredAsync == null, "deferred set");
      check("cancel3: NOT_INTERRUPTIBLE no raise", f.raised == null && !f.deliveringAsync, "raised");
      check("cancel3: NOT_INTERRUPTIBLE cancel attempted", cancels.get() == 1, "cancels=" + cancels.get());
    }
  }

  private static void ifaceInventoryPin() {
    String actual = inventoryFingerprint();
    check(
        "iface inventory pin",
        IFACE_INVENTORY_PIN.equals(actual),
        "expected pin drift:\n expected=" + IFACE_INVENTORY_PIN + "\n actual=" + actual);
    check("RtsLock.LOCK identity", RtsLock.LOCK != null && RtsLock.LOCK.getClass() == Object.class, "");
  }

  private static void drainCapabilityInbox() {
    Capability cap = new Capability(0);
    cap.drainInbox(); // named safe-point seam; no-op until Goal 0023
    Scheduler s = new Scheduler(1);
    Fiber f = s.newFiber(0);
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "drain-done", 0, 0, 0, 0);
    int status = Dispatcher.run(f);
    check("drain: Capability.drainInbox reachable via Dispatcher", status == Abi.DONE, "status " + status);
  }

  static String inventoryFingerprint() {
    Class<?>[] permitted = Message.class.getPermittedSubclasses();
    TreeSet<String> names = new TreeSet<>();
    if (permitted != null) {
      for (Class<?> c : permitted) {
        names.add(c.getSimpleName());
      }
    }
    return methodsOf(Blocker.class)
        + "CancelResult.values="
        + Arrays.toString(CancelResult.values())
        + ";"
        + "FiberState.values="
        + Arrays.toString(FiberState.values())
        + ";"
        + "Interruptibility.values="
        + Arrays.toString(Interruptibility.values())
        + ";"
        + "Message.permits="
        + names
        + ";"
        + methodsOf(ResumePoint.class)
        + methodsOf(Stack.class)
        + "WaitEdge.Kind.values="
        + Arrays.toString(WaitEdge.Kind.values())
        + ";"
        + methodsOf(Waker.class);
  }

  private static String methodsOf(Class<?> type) {
    Method[] ms = type.getDeclaredMethods();
    Arrays.sort(ms, (a, b) -> a.getName().compareTo(b.getName()));
    StringBuilder sb = new StringBuilder();
    for (Method m : ms) {
      if (m.isSynthetic()) {
        continue;
      }
      sb.append(type.getSimpleName()).append('.').append(m.getName()).append('(');
      Class<?>[] pts = m.getParameterTypes();
      for (int i = 0; i < pts.length; i++) {
        if (i > 0) {
          sb.append(',');
        }
        sb.append(pts[i].getName());
      }
      sb.append(")=").append(m.getReturnType().getName()).append(';');
    }
    return sb.toString();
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
    private final List<Fiber> linked = new ArrayList<>();

    StubBlocker(Interruptibility interruptibility, CancelResult result) {
      this.interruptibility = interruptibility;
      this.result = result;
    }

    @Override
    public Interruptibility interruptibility() {
      return interruptibility;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      linked.add(fiber);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      if (result == CancelResult.REMOVED) {
        linked.remove(fiber);
      }
      return result;
    }
  }
}
