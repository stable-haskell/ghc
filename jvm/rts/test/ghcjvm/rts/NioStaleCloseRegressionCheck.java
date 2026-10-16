// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Deterministic NIO producer coverage for Goal 0024's exact-token resource close.
 *
 * <p>Source-only, failing-first regression: no execution result is claimed here.
 * On the tokenless parent, a delayed close cancels a later MVar wait and injects
 * RESOURCE_CLOSED; replaying a fresh close also injects it more than once.
 *
 * <p>Each close message comes from an actual owned {@link NioWait#close}, and is
 * removed from the owner inbox under {@link RtsLock#LOCK} before application.
 * Holding and reposting that message controls owner-delivery ordering. It does
 * not simulate a real selector-thread race or test selector readiness/credits.
 * There are no sleeps, worker threads, reflection, or production test hooks.
 *
 * <p>Run after building RTS/test classes: {@code timeout 120 java
 * --enable-native-access=ALL-UNNAMED -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.NioStaleCloseRegressionCheck}.
 */
public final class NioStaleCloseRegressionCheck {
  private NioStaleCloseRegressionCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  /** Minimal materialized return point; this harness never dispatches it. */
  private static final class Resume extends Code implements ResumePoint {
    private final Info frame =
        Info.block(this, 0, Abi.RETURN_POINT, "<nio-close-resume>", 0, 1, 1, 1);

    @Override
    public Info info() {
      return frame;
    }

    @Override
    public Info info(int label) {
      return frame;
    }

    @Override
    public int run(int label, Fiber fiber) {
      return Abi.RETURN;
    }
  }

  private static Fiber newWaiter(Scheduler scheduler) {
    Fiber fiber = scheduler.newFiber(0);
    Resume resume = new Resume();
    fiber.pushW(0x123456789abcdefL);
    fiber.pushR(new Object());
    fiber.pushInfo(resume.info());
    fiber.next = resume.info();
    return fiber;
  }

  /** Copy live storage during capture; never retain the exported view/banks. */
  private static final class StackImage {
    private final long[] words;
    private final Object[] refs;
    private final int committedWords;
    private final int committedRefs;
    private final Info next;
    private final long framesPushed;

    StackImage(Fiber fiber) {
      Fiber.StackView view = fiber.exportForClone();
      words = Arrays.copyOf(view.ws, view.wsp);
      refs = Arrays.copyOf(view.rs, view.rsp);
      committedWords = view.committedW;
      committedRefs = view.committedR;
      next = fiber.next;
      framesPushed = fiber.framesPushed;
    }

    boolean unchanged(Fiber fiber) {
      Fiber.StackView view = fiber.exportForClone();
      if (view.wsp != words.length || view.rsp != refs.length
          || view.committedW != committedWords || view.committedR != committedRefs
          || fiber.next != next || fiber.framesPushed != framesPushed) {
        return false;
      }
      for (int i = 0; i < words.length; i++) {
        if (view.ws[i] != words[i]) {
          return false;
        }
      }
      for (int i = 0; i < refs.length; i++) {
        if (view.rs[i] != refs[i]) {
          return false;
        }
      }
      return true;
    }
  }

  /** Capture only the message emitted by NioWait; no message-shape adaptation. */
  private static Message captureClose(Capability owner, Fiber target) {
    synchronized (RtsLock.LOCK) {
      Message message = owner.inbox.pollFirst();
      if (!(message instanceof MessageBlockedIndefinitely close)
          || close.target() != target
          || !HsException.RESOURCE_CLOSED.equals(close.exception().tag())
          || !owner.inbox.isEmpty()) {
        throw new IllegalStateException("expected one NioWait RESOURCE_CLOSED message");
      }
      return message;
    }
  }

  private static List<Fiber> runQueue(Capability owner) {
    synchronized (RtsLock.LOCK) {
      return List.copyOf(owner.runq);
    }
  }

  private static boolean parked(Fiber fiber, Object blocker, Object token) {
    return fiber.state == FiberState.BLOCKED && fiber.blockedOn == blocker
        && fiber.waitToken == token && fiber.pendingAsyncCount() == 0;
  }

  /** A real NIO close must not detach, enqueue, or raise into a later wait. */
  private static void delayedClosePreservesLaterMVarWait() throws IOException {
    Scheduler scheduler = new Scheduler(1);
    NioWait nio = null;
    try {
      nio = new NioWait(scheduler.trace);
      Capability owner = scheduler.caps.get(0);
      Fiber target = newWaiter(scheduler);
      NioWait.Registration registration = nio.waitReadable(target);
      Object oldToken = target.waitToken;
      nio.close();
      Message oldClose = captureClose(owner, target);
      check("delayed: close waits for owner application",
          parked(target, registration, oldToken), "state=" + target.state);

      // The test withholds the close while an old-token wake completes this
      // wait. This is deliberate owner-delivery ordering, not a producer race.
      scheduler.postToOwner(target, new MessageWakeup(target, oldToken));
      owner.drainInbox();
      check("delayed: old-token wake completes the NIO wait",
          target.state == FiberState.READY && target.blockedOn == null
              && target.waitToken == null && target.pendingAsyncCount() == 0
              && runQueue(owner).equals(List.of(target)),
          "state=" + target.state + " pending=" + target.pendingAsyncSnapshot());

      // Model the owner dequeuing and dispatching the fiber before a new park,
      // as in StaleCloseRegressionCheck's simulated redispatch path.
      synchronized (RtsLock.LOCK) {
        owner.runq.remove(target);
        target.state = FiberState.RUNNING;
      }
      MVar mvar = new MVar(scheduler.trace);
      check("delayed: target parks on a new MVar wait", mvar.take(target) == Abi.BLOCK,
          "state=" + target.state);
      Object newToken = target.waitToken;
      Fiber bystander = newWaiter(scheduler);
      check("delayed: unrelated waiter parks", mvar.take(bystander) == Abi.BLOCK,
          "state=" + bystander.state);
      Object bystanderToken = bystander.waitToken;
      StackImage targetStack = new StackImage(target);
      StackImage bystanderStack = new StackImage(bystander);
      List<Fiber> queueBefore = runQueue(owner);
      check("delayed: new wait has a distinct live edge",
          newToken != oldToken && newToken instanceof WaitEdge edge
              && edge.state() == WaitEdge.State.BLOCKED && mvar.waiters() == 2,
          "newToken=" + newToken + " waiters=" + mvar.waiters());

      scheduler.postToOwner(target, oldClose);
      owner.drainInbox();
      check("delayed: stale close preserves new wait and async state",
          parked(target, mvar, newToken)
              && ((WaitEdge) newToken).state() == WaitEdge.State.BLOCKED,
          "state=" + target.state + " pending=" + target.pendingAsyncSnapshot());
      check("delayed: stale close preserves waiter and run queues",
          mvar.waiters() == 2 && runQueue(owner).equals(queueBefore),
          "waiters=" + mvar.waiters() + " runq=" + runQueue(owner));
      check("delayed: stale close preserves the explicit stack",
          targetStack.unchanged(target), "stack or resume point changed");
      check("delayed: unrelated waiter is untouched",
          parked(bystander, mvar, bystanderToken) && bystanderStack.unchanged(bystander),
          "state=" + bystander.state + " pending=" + bystander.pendingAsyncSnapshot());

      // Exercise the retained queue, rather than relying only on its count:
      // the target remains first and each ordinary put hands off exactly once.
      Fiber producer = scheduler.newFiber(0);
      Object first = new Object();
      producer.r[1] = first;
      check("delayed: first ordinary put succeeds", mvar.put(producer) == Abi.CONTINUE,
          "put blocked");
      owner.drainInbox();
      check("delayed: new target wait still receives its own handoff",
          target.state == FiberState.READY && target.blockedOn == null
              && target.waitToken == null && target.r[0] == first
              && target.pendingAsyncCount() == 0 && mvar.waiters() == 1
              && parked(bystander, mvar, bystanderToken),
          "target=" + target.state + " bystander=" + bystander.state);
      Object second = new Object();
      producer.r[1] = second;
      check("delayed: second ordinary put succeeds", mvar.put(producer) == Abi.CONTINUE,
          "put blocked");
      owner.drainInbox();
      check("delayed: unrelated waiter receives its own handoff once",
          bystander.state == FiberState.READY && bystander.blockedOn == null
              && bystander.waitToken == null && bystander.r[0] == second
              && bystander.pendingAsyncCount() == 0 && mvar.waiters() == 0
              && target.r[0] == first && targetStack.unchanged(target)
              && bystanderStack.unchanged(bystander),
          "waiters=" + mvar.waiters() + " bystander=" + bystander.state);
    } finally {
      try {
        if (nio != null) {
          nio.close();
        }
      } finally {
        scheduler.shutdown();
      }
    }
  }

  /** Fresh close keeps its acceptance meaning, and repeated delivery is inert. */
  private static void freshCloseAppliesExactlyOnce() throws IOException {
    Scheduler scheduler = new Scheduler(1);
    NioWait nio = null;
    try {
      nio = new NioWait(scheduler.trace);
      Capability owner = scheduler.caps.get(0);
      Fiber target = newWaiter(scheduler);
      nio.waitReadable(target);
      Fiber bystander = newWaiter(scheduler);
      MVar other = new MVar(scheduler.trace);
      check("fresh: unrelated waiter parks", other.take(bystander) == Abi.BLOCK,
          "state=" + bystander.state);
      Object bystanderToken = bystander.waitToken;
      StackImage targetStack = new StackImage(target);
      StackImage bystanderStack = new StackImage(bystander);

      nio.close();
      Message close = captureClose(owner, target);
      scheduler.postToOwner(target, close);
      owner.drainInbox();
      List<AsyncReq> accepted = target.pendingAsyncSnapshot();
      check("fresh: close injects exactly one RESOURCE_CLOSED",
          accepted.size() == 1
              && HsException.RESOURCE_CLOSED.equals(accepted.get(0).exception.tag()),
          "pending=" + accepted);
      check("fresh: close detaches and queues its target once",
          target.state == FiberState.READY && target.blockedOn == null
              && target.waitToken == null && runQueue(owner).equals(List.of(target)),
          "state=" + target.state + " runq=" + runQueue(owner));
      check("fresh: close preserves the explicit stack",
          targetStack.unchanged(target), "stack or resume point changed");
      check("fresh: unrelated waiter remains untouched",
          parked(bystander, other, bystanderToken) && other.waiters() == 1
              && bystanderStack.unchanged(bystander),
          "state=" + bystander.state + " waiters=" + other.waiters());

      // Replay the actual producer message twice, then repeat close and drain.
      // None may append another async request or enqueue a duplicate target.
      scheduler.postToOwner(target, close);
      scheduler.postToOwner(target, close);
      owner.drainInbox();
      nio.close();
      owner.drainInbox();
      List<AsyncReq> afterReplay = target.pendingAsyncSnapshot();
      check("fresh: replay and repeated close inject nothing further",
          accepted.size() == 1 && afterReplay.size() == 1
              && afterReplay.get(0) == accepted.get(0),
          "pending=" + afterReplay);
      check("fresh: replay preserves settled target and queue",
          target.state == FiberState.READY && target.blockedOn == null
              && target.waitToken == null && targetStack.unchanged(target)
              && runQueue(owner).equals(List.of(target)),
          "state=" + target.state + " runq=" + runQueue(owner));
      check("fresh: replay leaves unrelated waiter unchanged",
          parked(bystander, other, bystanderToken) && other.waiters() == 1
              && ((WaitEdge) bystanderToken).state() == WaitEdge.State.BLOCKED
              && bystanderStack.unchanged(bystander),
          "state=" + bystander.state + " pending=" + bystander.pendingAsyncSnapshot());
    } finally {
      try {
        if (nio != null) {
          nio.close();
        }
      } finally {
        scheduler.shutdown();
      }
    }
  }

  public static void main(String[] args) throws IOException {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    delayedClosePreservesLaterMVarWait();
    freshCloseAppliesExactlyOnce();
    System.out.println("nio-staleclose-checks " + passed + " passed, "
        + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
