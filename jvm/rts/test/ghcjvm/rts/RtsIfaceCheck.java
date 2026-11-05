// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;
import java.lang.reflect.RecordComponent;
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
   * Mechanical pin of the frozen SPI surface (F7-10 / F7R-4). Includes method
   * descriptors, Message record components, and park/reEnter/drainInbox SPI
   * signatures. Bump deliberately when the W0.7 surface changes.
   *
   * <p>Mutation expectations: M1 {@code MessageHandOffComplete.payloadSlot}
   * {@code Object}→{@code int} must turn the pin red; M3 {@code Fiber.park}
   * return type {@code Object}→{@code WaitEdge} must turn the pin red (F7D-4).
   */
  static final String IFACE_INVENTORY_PIN =
      "Blocker.afterWake(ghcjvm.rts.Fiber,java.lang.Object)=void;"
          + "Blocker.cancel(ghcjvm.rts.Fiber,java.lang.Object)=ghcjvm.rts.CancelResult;"
          + "Blocker.interruptibility()=ghcjvm.rts.Interruptibility;"
          + "Blocker.link(ghcjvm.rts.Fiber,ghcjvm.rts.WaitEdge)=void;"
          + "CancelResult.values=[REMOVED, LOST, NOT_INTERRUPTIBLE];"
          + "Capability.drainInbox()=void;"
          + "Fiber.park(ghcjvm.rts.Fiber,ghcjvm.rts.Blocker,ghcjvm.rts.WaitEdge)=java.lang.Object;"
          + "FiberState.values=[RUNNING, BLOCKED, READY, DONE];"
          + "Info.reEnter()=ghcjvm.rts.Info;"
          + "Interruptibility.values=[UNINTERRUPTIBLE, INTERRUPTIBLE, DEFERRED_TO_CALL_RETURN];"
          + "Message.permits=[MessageBlackHoleWake, MessageBlockedIndefinitely, MessageFdComplete,"
          + " MessageFdReadyComplete, MessageHandOffComplete, MessageSafeIoComplete, MessageShutdown,"
          + " MessageThrowTo, MessageWakeup];"
          + "Message.target()=ghcjvm.rts.Fiber;"
          + "MessageBlackHoleWake.record=[target:ghcjvm.rts.Fiber,token:java.lang.Object];"
          // Exact-token close: the record gains the token component,
          // converging the last outlier with every other completion message.
          + "MessageBlockedIndefinitely.record=[exception:ghcjvm.rts.HsException,target:ghcjvm.rts.Fiber,token:java.lang.Object];"
          + "MessageFdComplete.record=[failureText:java.lang.String,outcome:ghcjvm.rts.MessageFdComplete$Outcome,target:ghcjvm.rts.Fiber,token:java.lang.Object];"
          + "MessageFdReadyComplete.record=[errno:int,result:int,target:ghcjvm.rts.Fiber,token:java.lang.Object];"
          + "MessageHandOffComplete.record=[payloadSlot:java.lang.Object,target:ghcjvm.rts.Fiber,token:java.lang.Object];"
          + "MessageSafeIoComplete.record=[errno:int,failureText:java.lang.String,result:long,target:ghcjvm.rts.Fiber,token:java.lang.Object];"
          + "MessageShutdown.record=[target:ghcjvm.rts.Fiber];"
          + "MessageThrowTo.record=[exception:ghcjvm.rts.HsException,maskAware:boolean,sender:ghcjvm.rts.Fiber,target:ghcjvm.rts.Fiber];"
          + "MessageWakeup.record=[target:ghcjvm.rts.Fiber,token:java.lang.Object];"
          + "ReEnter.frame()=ghcjvm.rts.Info;"
          + "ReEnter.isReEnter(ghcjvm.rts.Info)=boolean;"
          + "ResumePoint.info()=ghcjvm.rts.Info;"
          + "Stack.depthRefs()=int;Stack.depthWords()=int;Stack.popR()=java.lang.Object;"
          + "Stack.popW()=long;Stack.pushInfo(ghcjvm.rts.Info)=void;Stack.pushR(java.lang.Object)=void;"
          + "Stack.pushW(long)=void;Stack.reserve(int,int)=boolean;Stack.summary()=java.lang.String;"
          + "Stack.topInfo()=ghcjvm.rts.Info;"
          + "WaitEdge.EdgeClass.values=[RESOURCE_TO_WAITER, ADMIN_ONLY];"
          + "WaitEdge.Kind.values=[STM_RETRY, TIMER, NIO, BOUND_PARK, STABLE_PTR, MVAR, BLACK_HOLE, THROWTO_SENDER, SAFE_STRERROR, FD_READ, FD_WRITE];"
          + "WaitEdge.State.values=[BLOCKED, AWAKE, CANCELLED];"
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
    parkTwiceThroughDispatcher();
    blockerCancelLost();
    blockerCancelRemoved();
    blockerNotInterruptible();
    wakerMessageShape();
    reEnterEnter();
    reEnterThroughDispatcherChecking();
    dispatcherParkResumeAssert();
    cancelResultThreeWay();
    deferredRespectsMask();
    throwToAckTiedToDelivered();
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

  /**
   * F7R-1: READY→RUNNING on dispatch entry so the same fiber can park twice
   * through {@link Dispatcher#run} after a REMOVED cancel (or owner wake).
   */
  private static void parkTwiceThroughDispatcher() {
    StubBlocker b = new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.REMOVED);
    Scheduler sched = new Scheduler(1);
    Fiber f = MVarCheck.newUnqueued(sched, 0);
    AtomicInteger parks = new AtomicInteger();
    f.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                fiber.next = ReEnter.frame();
                WaitEdge edge =
                    new WaitEdge(
                        WaitEdge.Kind.MVAR,
                        WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                        "repark-" + parks.get(),
                        fiber,
                        30L + parks.get());
                Fiber.park(fiber, b, edge);
                parks.incrementAndGet();
                return Abi.BLOCK;
              }

              @Override
              public Info info(int label) {
                return Info.block(this, 0, Abi.FUNCTION, "repark", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "repark",
            0,
            0,
            0,
            0);
    int first = Dispatcher.run(f);
    check("repark: first park returns BLOCK", first == Abi.BLOCK, "status " + first);
    check("repark: first state BLOCKED", f.state == FiberState.BLOCKED, "got " + f.state);
    check("repark: first park count", parks.get() == 1, "parks=" + parks.get());
    // Owner cancel REMOVED → READY (same as clearBlockForAsync).
    f.clearBlockForAsync();
    check("repark: after cancel READY", f.state == FiberState.READY, "got " + f.state);
    // Resume through dispatcher: READY→RUNNING then park again.
    f.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                fiber.next = ReEnter.frame();
                WaitEdge edge =
                    new WaitEdge(
                        WaitEdge.Kind.MVAR,
                        WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                        "repark-2",
                        fiber,
                        31L);
                Fiber.park(fiber, b, edge);
                parks.incrementAndGet();
                return Abi.BLOCK;
              }

              @Override
              public Info info(int label) {
                return Info.block(this, 0, Abi.FUNCTION, "repark-2", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "repark-2",
            0,
            0,
            0,
            0);
    boolean threw = false;
    int second = Abi.FAULT;
    try {
      second = Dispatcher.run(f);
    } catch (IllegalStateException e) {
      threw = true;
    }
    check("repark: second park does not throw", !threw, "IllegalStateException");
    check("repark: second park returns BLOCK", second == Abi.BLOCK, "status " + second);
    check("repark: second state BLOCKED", f.state == FiberState.BLOCKED, "got " + f.state);
    check("repark: parked twice", parks.get() == 2, "parks=" + parks.get());

    // DONE fiber must still refuse park.
    Fiber done = new Fiber(8, 64, false);
    done.state = FiberState.DONE;
    done.next = ReEnter.frame();
    boolean doneRefused = false;
    try {
      Fiber.park(
          done,
          b,
          new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "done", done, 32L));
    } catch (IllegalStateException e) {
      doneRefused = e.getMessage() != null && e.getMessage().contains("RUNNING");
    }
    check("repark: DONE refuses park", doneRefused, "expected RUNNING precondition");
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
    Scheduler sched = new Scheduler(1);
    Fiber f = MVarCheck.newUnqueued(sched, 0);
    Fiber sender = MVarCheck.newUnqueued(sched, 0);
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
        "WaitEdge.Kind BLACK_HOLE/THROWTO_SENDER/SAFE_STRERROR",
        WaitEdge.Kind.BLACK_HOLE != null
            && WaitEdge.Kind.THROWTO_SENDER != null
            && WaitEdge.Kind.SAFE_STRERROR != null,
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
      Scheduler sched = new Scheduler(1);
      Fiber f = MVarCheck.newUnqueued(sched, 0);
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
      Scheduler sched = new Scheduler(1);
      Fiber f = MVarCheck.newUnqueued(sched, 0);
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
      Scheduler sched = new Scheduler(1);
      Fiber f = MVarCheck.newUnqueued(sched, 0);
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

  /**
   * F7R-2(a): a deferred (LOST) request must honour the mask at the safe point
   * that would raise it — same predicate as a READY pending request.
   */
  private static void deferredRespectsMask() {
    HsException ex = new HsException("deferred-mask", null);
    StubBlocker b = new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.LOST);
    Scheduler sched = new Scheduler(1);
    Fiber f = MVarCheck.newUnqueued(sched, 0);
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "dm", f, 40L);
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
                return Info.block(this, 0, Abi.FUNCTION, "dm-park", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "dm-park",
            0,
            0,
            0,
            0);
    Dispatcher.run(f);
    f.asyncHarness.throwTo(f, ex, "dm-test");
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "dm-defer", 0, 0, 0, 0);
    Dispatcher.run(f);
    check("defer-mask: deferred after LOST", f.deferredAsync != null, "no deferred");
    f.mask = AsyncHarness.MASKED_UNINTERRUPTIBLE;
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "dm-masked", 0, 0, 0, 0);
    int masked = Dispatcher.run(f);
    check(
        "defer-mask: mask=2 does not raise deferred",
        f.raised == null && f.deferredAsync != null && masked == Abi.DONE,
        "raised=" + f.raised + " deferred=" + f.deferredAsync + " status=" + masked);
    f.mask = AsyncHarness.UNMASKED;
    f.next = Info.block(new Done(), 0, Abi.FUNCTION, "dm-unmasked", 0, 0, 0, 0);
    int unmasked = Dispatcher.run(f);
    check(
        "defer-mask: UNMASKED raises deferred",
        f.raised == ex && f.deferredAsync == null,
        "status " + unmasked + " raised=" + f.raised);
  }

  /**
   * F7R-2(b): Scheduler.throwTo must ack the sender whose request was raised,
   * not a later caller that merely triggered deferred delivery.
   */
  private static void throwToAckTiedToDelivered() {
    Scheduler s = new Scheduler(1);
    // operator decision 2026-09-23: harness carrier bind
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber senderA = s.newFiber(0);
      Fiber senderB = s.newFiber(0);
      // Drain runq so throwTo does not race with step.
      synchronized (RtsLock.LOCK) {
        for (Fiber f : s.caps.get(0).runq) {
          f.runQueueCap = -1;
        }
        s.caps.get(0).runq.clear();
      }

      HsException exA = new HsException("fromA", null);
      HsException exB = new HsException("fromB", null);
      StubBlocker b = new StubBlocker(Interruptibility.INTERRUPTIBLE, CancelResult.LOST);
      WaitEdge edge =
          new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "ack", target, 41L);
      target.next = ReEnter.frame();
      target.state = FiberState.RUNNING;
      Fiber.park(target, b, edge);

      String ackA = s.throwTo(senderA, target, exA);
      check("throwto-ack: A blocked after LOST defer", "blocked".equals(ackA), "ackA=" + ackA);
      check("throwto-ack: A deferred present", target.deferredAsync != null, "no deferred");
      // W0.7 freeze Rev 1 (DO-1 / FR-2): BlockedOnMsgThrowTo — per-request Blocker,
      // not the target Fiber and not the target's own wait (Exception.cmm:352).
      check(
          "throwto-ack: A blocked on throwTo Blocker",
          senderA.blockedOn instanceof Blocker
              && senderA.blockedOn != target
              && senderA.blockedOn != target.blockedOn
              && senderA.blockedOn != b,
          "A.blockedOn=" + senderA.blockedOn + " targetWait=" + target.blockedOn);

      String ackB = s.throwTo(senderB, target, exB);
      check("throwto-ack: B not delivered for A's raise", "blocked".equals(ackB), "ackB=" + ackB);
      check("throwto-ack: raised exception is A's", target.raised == exA, "raised=" + target.raised);
      // FR-1: move shared s.async.lastRaised → per-owner harness (DN-3); keep attribution.
      AsyncReq delivered = target.asyncHarness == null ? null : target.asyncHarness.lastRaised();
      check(
          "throwto-ack: A's request delivered",
          delivered != null && delivered.exception == exA && delivered.sender == senderA,
          "last=" + delivered);
      check(
          "throwto-ack: A released when its exception raised",
          senderA.blockedOn == null,
          "A still blockedOn=" + senderA.blockedOn);
      check(
          "throwto-ack: B waits on throwTo Blocker; B's request still pending",
          senderB.blockedOn instanceof Blocker
              && senderB.blockedOn != target
              && senderB.blockedOn != b
              && senderB.blockedOn != target.blockedOn
              && target.pendingAsyncCount() == 1,
          "B.blockedOn=" + senderB.blockedOn + " pending=" + target.pendingAsyncCount());
      boolean aAcked =
          s.trace.stream().anyMatch(t -> t.equals("throwto-ack " + senderA.id + " delivered"));
      boolean bAcked =
          s.trace.stream().anyMatch(t -> t.equals("throwto-ack " + senderB.id + " delivered"));
      check("throwto-ack: trace acks A not B", aAcked && !bAcked, "trace=" + s.trace);
    } finally {
      s.unbindCarrier(0);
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
    StringBuilder records = new StringBuilder();
    if (permitted != null) {
      Class<?>[] sorted = permitted.clone();
      Arrays.sort(sorted, (a, b) -> a.getSimpleName().compareTo(b.getSimpleName()));
      for (Class<?> c : sorted) {
        names.add(c.getSimpleName());
        records.append(recordComponentsOf(c));
      }
    }
    return methodsOf(Blocker.class)
        + "CancelResult.values="
        + Arrays.toString(CancelResult.values())
        + ";"
        + methodOf(Capability.class, "drainInbox")
        + methodOf(Fiber.class, "park", Fiber.class, Blocker.class, WaitEdge.class)
        + "FiberState.values="
        + Arrays.toString(FiberState.values())
        + ";"
        + methodOf(Info.class, "reEnter")
        + "Interruptibility.values="
        + Arrays.toString(Interruptibility.values())
        + ";"
        + "Message.permits="
        + names
        + ";"
        + methodOf(Message.class, "target")
        + records
        + methodOf(ReEnter.class, "frame")
        + methodOf(ReEnter.class, "isReEnter", Info.class)
        + methodsOf(ResumePoint.class)
        + methodsOf(Stack.class)
        + "WaitEdge.EdgeClass.values="
        + Arrays.toString(WaitEdge.EdgeClass.values())
        + ";"
        + "WaitEdge.Kind.values="
        + Arrays.toString(WaitEdge.Kind.values())
        + ";"
        + "WaitEdge.State.values="
        + Arrays.toString(WaitEdge.State.values())
        + ";"
        + methodsOf(Waker.class);
  }

  private static String recordComponentsOf(Class<?> type) {
    if (!type.isRecord()) {
      return "";
    }
    RecordComponent[] comps = type.getRecordComponents();
    RecordComponent[] sorted = comps.clone();
    Arrays.sort(sorted, (a, b) -> a.getName().compareTo(b.getName()));
    StringBuilder sb = new StringBuilder();
    sb.append(type.getSimpleName()).append(".record=[");
    for (int i = 0; i < sorted.length; i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(sorted[i].getName()).append(':').append(sorted[i].getType().getName());
    }
    sb.append("];");
    return sb.toString();
  }

  /** One named method's descriptor, in the same shape as {@link #methodsOf}. */
  private static String methodOf(Class<?> type, String name, Class<?>... params) {
    Method m;
    try {
      m = type.getDeclaredMethod(name, params);
    } catch (NoSuchMethodException e) {
      return type.getSimpleName() + "." + name + "=MISSING;";
    }
    StringBuilder sb = new StringBuilder();
    sb.append(type.getSimpleName()).append('.').append(m.getName()).append('(');
    Class<?>[] ps = m.getParameterTypes();
    for (int i = 0; i < ps.length; i++) {
      if (i > 0) {
        sb.append(',');
      }
      sb.append(ps[i].getName());
    }
    sb.append(")=").append(m.getReturnType().getName()).append(';');
    return sb.toString();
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
