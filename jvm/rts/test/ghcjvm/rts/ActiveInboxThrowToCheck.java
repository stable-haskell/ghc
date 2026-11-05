// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * D-014 repro (failing-first, deterministic, source-only, EXECUTION UNRUN).
 *
 * <p>Defect: an inbox {@link MessageThrowTo} applied while its target is the
 * currently-dispatching fiber re-queues that fiber via {@code ready()}, and the
 * DONE path leaves the stale run-queue entry behind — so the target is
 * dispatched a second time after it is already DONE.
 *
 * <p>Gap vs the existing {@link ThrowToDeliveryCheck} coverage: DO-2 commits
 * {@code deliveringAsync} directly (no inbox, no {@code ready}); TT-2
 * "running" posts while the target sits on the run queue <em>before</em>
 * dispatch (queued-before-dispatch). Neither drains an inbox message for the
 * fiber that is <em>currently dispatching</em> (RUNNING, off the run queue,
 * inside {@link Dispatcher#run}).
 *
 * <p>Nothing here is executed: no compile, no Java, no Nix, no probes, no
 * tests were run. Frozen and untouched: the {@code applyWake} token contract
 * (D-028 review), migrate (D-015, not in this batch), and all production files
 * ({@code Scheduler}, {@code Capability}, {@code Dispatcher} are read-only
 * reference).
 */
public final class ActiveInboxThrowToCheck {
  private ActiveInboxThrowToCheck() {}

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
    activeInboxSelfThrow();
    queuedBeforeDispatch();
    yieldRequeuesRunning();
    blockedTargetDelivery();
    selfDoneTerminal();
    recursiveEntryRefused();
    throwDuringDispatch();
    directNestedRunOneRefused();
    nestedPublicEntriesRefused();
    nestedFaultedSiblingRefused();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("active-inbox-throwto-cases " + passed);
  }

  /**
   * D-014 repro: real code posts a {@link MessageThrowTo} to the SELF executing
   * fiber (sender is a distinct harness fiber) via {@code postToOwner}; the
   * body returns CONTINUE; the mid-dispatch inbox drain delivers; the delivery
   * is caught; then Stop ends the fiber. Expected: run queue empty afterwards,
   * no second dispatch of the target, no EXIT_FAULT. Fails while
   * {@code applyThrowToMessage} readies the currently-dispatching fiber.
   */
  private static void activeInboxSelfThrow() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      target.mask = Abi.UNMASKED;
      AtomicBoolean handlerRan = new AtomicBoolean();
      AtomicInteger bodyRuns = new AtomicInteger();
      AtomicInteger handlerRuns = new AtomicInteger();
      CountingHandler handler = new CountingHandler(handlerRan, handlerRuns, "d14");
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "d14-h", 0, 0, 0, 0);
      if (!CatchFrame.push(target, handler.self, Abi.UNMASKED)) {
        check("D-014: catch push", false, "reserve failed");
        return;
      }
      HsException ex = new HsException(HsException.USER, "d14");
      PostToSelf body = new PostToSelf(s, sender, ex, bodyRuns);
      target.next = Info.block(body, 0, Abi.FUNCTION, "d14-body", 0, 0, 0, 0);
      addRunq(s, target);
      boolean first = s.stepCapability(0);
      int runqAfterFirst = runqSize(s, 0);
      boolean second = s.stepCapability(0);
      check(
          "D-014: delivery caught by handler",
          first && handlerRan.get() && handler.payloadOk.get() && handler.raisedClear.get(),
          "first=" + first + " saw=" + handlerRan.get()
              + " payloadOk=" + handler.payloadOk.get()
              + " raisedClear=" + handler.raisedClear.get());
      check(
          "D-014: run queue empty after dispatch",
          runqAfterFirst == 0,
          "runq=" + runqAfterFirst + " bodyRuns=" + bodyRuns.get());
      check(
          "D-014: no second dispatch of the target",
          !second && bodyRuns.get() == 1 && handlerRuns.get() == 1,
          "second=" + second + " bodyRuns=" + bodyRuns.get()
              + " handlerRuns=" + handlerRuns.get());
      check(
          "D-014: target DONE with no fault",
          target.state == FiberState.DONE
              && target.faultMessage() == null
              && s.exitStatus() != Abi.EXIT_FAULT,
          "state=" + target.state + " fault=" + target.faultMessage()
              + " exit=" + s.exitStatus());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Control: the same inbox message posted while the target sits on the run
   * queue before dispatch (the TT-2 "running" shape). The pre-dispatch drain
   * delivers before the body runs; {@code ready()} is a no-op duplicate. Passes
   * with and without the D-014 fix.
   */
  private static void queuedBeforeDispatch() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      target.mask = Abi.UNMASKED;
      AtomicBoolean handlerRan = new AtomicBoolean();
      AtomicInteger bodyRuns = new AtomicInteger();
      AtomicInteger handlerRuns = new AtomicInteger();
      CountingHandler handler = new CountingHandler(handlerRan, handlerRuns, "d14q");
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "d14q-h", 0, 0, 0, 0);
      if (!CatchFrame.push(target, handler.self, Abi.UNMASKED)) {
        check("D-014q: catch push", false, "reserve failed");
        return;
      }
      HsException ex = new HsException(HsException.USER, "d14q");
      DoneIfRun body = new DoneIfRun(bodyRuns);
      target.next = Info.block(body, 0, Abi.FUNCTION, "d14q-body", 0, 0, 0, 0);
      addRunq(s, target);
      s.postToOwner(target, new MessageThrowTo(target, sender, ex, true));
      boolean first = s.stepCapability(0);
      int runqAfterFirst = runqSize(s, 0);
      boolean second = s.stepCapability(0);
      check(
          "D-014q: pre-dispatch delivery caught, body never ran",
          first && handlerRan.get() && handler.payloadOk.get() && handler.raisedClear.get()
              && bodyRuns.get() == 0,
          "first=" + first + " saw=" + handlerRan.get()
              + " payloadOk=" + handler.payloadOk.get()
              + " bodyRuns=" + bodyRuns.get());
      check(
          "D-014q: run queue empty, no second dispatch",
          runqAfterFirst == 0 && !second && handlerRuns.get() == 1,
          "runq=" + runqAfterFirst + " second=" + second + " handlerRuns=" + handlerRuns.get());
      check(
          "D-014q: target DONE with no fault",
          target.state == FiberState.DONE
              && target.faultMessage() == null
              && s.exitStatus() != Abi.EXIT_FAULT,
          "state=" + target.state + " fault=" + target.faultMessage()
              + " exit=" + s.exitStatus());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Control: a fiber that yields must be re-dispatched. The YIELD arm readies a
   * RUNNING, off-run-queue fiber <em>after</em> {@link Dispatcher#run} returns —
   * so a D-014 fix must not reject-all-RUNNING in {@code ready()}; new queued
   * fibers and YIELD legitimately need that state. Passes with and without the
   * fix.
   */
  private static void yieldRequeuesRunning() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      clearRunq(s);
      AtomicInteger runs = new AtomicInteger();
      YieldOnce body = new YieldOnce(runs);
      f.next = Info.block(body, 0, Abi.FUNCTION, "d14y-body", 0, 0, 0, 0);
      addRunq(s, f);
      boolean first = s.stepCapability(0);
      boolean second = s.stepCapability(0);
      int runqAfter = runqSize(s, 0);
      boolean third = s.stepCapability(0);
      check(
          "D-014y: YIELD requeued the RUNNING fiber",
          first && second && runs.get() == 2,
          "first=" + first + " second=" + second + " runs=" + runs.get());
      check(
          "D-014y: settled with empty run queue and no fault",
          runqAfter == 0 && !third
              && f.state == FiberState.DONE
              && f.faultMessage() == null
              && s.exitStatus() != Abi.EXIT_FAULT,
          "runq=" + runqAfter + " third=" + third + " state=" + f.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Control: an inbox throwTo for a <em>different</em> blocked target (MVar
   * park) posted mid-dispatch of the running fiber still delivers and readies
   * that blocked target. Passes with and without the D-014 fix; pins that the
   * fix seam only skips the currently-dispatching fiber.
   */
  private static void blockedTargetDelivery() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber main = s.newFiber(0);
      Fiber blocked = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      blocked.mask = Abi.UNMASKED;
      AtomicBoolean blockedSaw = new AtomicBoolean();
      AtomicInteger blockedRuns = new AtomicInteger();
      CountingHandler handler = new CountingHandler(blockedSaw, blockedRuns, "d14b");
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "d14b-h", 0, 0, 0, 0);
      if (!CatchFrame.push(blocked, handler.self, Abi.UNMASKED)) {
        check("D-014b: catch push", false, "reserve failed");
        return;
      }
      // A fresh fiber has next == null; MVar.take must park onto a VALID
      // continuation (TT-2 shape), or the park linkage is not live.
      blocked.next = ContinueResume.frame();
      MVar mvar = new MVar(s.trace);
      mvar.take(blocked);
      check(
          "D-014b: blocked parks with exact BLOCK and live link token",
          blocked.state == FiberState.BLOCKED
              && blocked.blockedOn == mvar
              && blocked.waitToken != null,
          "state=" + blocked.state + " blockedOn=" + blocked.blockedOn
              + " token=" + (blocked.waitToken != null));
      HsException ex = new HsException(HsException.USER, "d14b");
      PostToOther body = new PostToOther(s, blocked, sender, ex);
      main.next = Info.block(body, 0, Abi.FUNCTION, "d14b-body", 0, 0, 0, 0);
      addRunq(s, main);
      boolean first = s.stepCapability(0);
      boolean second = s.stepCapability(0);
      int runqAfter = runqSize(s, 0);
      boolean third = s.stepCapability(0);
      check(
          "D-014b: blocked target delivered and ran",
          first && second && blockedSaw.get() && handler.payloadOk.get() && handler.raisedClear.get()
              && blockedRuns.get() == 1,
          "first=" + first + " second=" + second + " saw=" + blockedSaw.get()
              + " runs=" + blockedRuns.get());
      check(
          "D-014b: both fibers settled, queue empty, no fault",
          main.state == FiberState.DONE
              && blocked.state == FiberState.DONE
              && runqAfter == 0 && !third
              && s.exitStatus() != Abi.EXIT_FAULT,
          "main=" + main.state + " blocked=" + blocked.state
              + " runq=" + runqAfter + " third=" + third + " exit=" + s.exitStatus());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Boundary: the fiber posts a throwTo to itself, then returns DONE
   * directly (no CONTINUE). The post-return drain meets a DONE fiber
   * and must release the sender without requeueing: no second
   * dispatch, empty queue, no fault.
   */
  private static void selfDoneTerminal() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      AtomicInteger bodyRuns = new AtomicInteger();
      HsException ex = new HsException(HsException.USER, "d14t");
      PostThenDone body = new PostThenDone(s, target, sender, ex, bodyRuns);
      target.next = Info.block(body, 0, Abi.FUNCTION, "d14t-body", 0, 0, 0, 0);
      addRunq(s, target);
      boolean first = s.stepCapability(0);
      boolean second = s.stepCapability(0);
      check(
          "D-014t: self-post then DONE stays terminal",
          first && !second && bodyRuns.get() == 1
              && target.state == FiberState.DONE
              && target.faultMessage() == null
              && s.exitStatus() != Abi.EXIT_FAULT
              && runqSize(s, 0) == 0,
          "first=" + first + " second=" + second + " bodyRuns=" + bodyRuns.get()
              + " state=" + target.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Refusal: a body that re-enters stepCapability on the same
   * scheduler mid-dispatch with a queued sibling present. The nested
   * entry must be refused (false) with the sibling and the carrier
   * binding unchanged — an unsupported recursive carrier run, not
   * Haskell recursion. Fails while re-entry dispatches the sibling.
   */
  private static void recursiveEntryRefused() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber runner = s.newFiber(0);
      Fiber sibling = s.newFiber(0);
      clearRunq(s);
      AtomicInteger runnerRuns = new AtomicInteger();
      AtomicInteger siblingRuns = new AtomicInteger();
      AtomicBoolean nestedRefused = new AtomicBoolean();
      sibling.next = Info.block(new CountRuns(siblingRuns), 0, Abi.FUNCTION, "d14r-sib", 0, 0, 0, 0);
      runner.next =
          Info.block(new ReentrantStep(s, runnerRuns, nestedRefused), 0, Abi.FUNCTION, "d14r-body", 0, 0, 0, 0);
      addRunq(s, runner);
      addRunq(s, sibling);
      boolean first = s.stepCapability(0);
      check(
          "D-014r: nested entry refused, sibling untouched",
          first && nestedRefused.get() && runnerRuns.get() == 1 && siblingRuns.get() == 0
              && runqSize(s, 0) == 1,
          "first=" + first + " refused=" + nestedRefused.get()
              + " runnerRuns=" + runnerRuns.get() + " siblingRuns=" + siblingRuns.get());
      check(
          "D-014r: carrier binding unchanged",
          s.caps.get(0).carrier == Thread.currentThread(),
          "carrier=" + s.caps.get(0).carrier);
      boolean second = s.stepCapability(0);
      check(
          "D-014r: sibling still dispatches after",
          second && siblingRuns.get() == 1 && sibling.state == FiberState.DONE
              && runqSize(s, 0) == 0,
          "second=" + second + " siblingRuns=" + siblingRuns.get());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Cleanup: bodies that throw Exception and Error mid-dispatch. The
   * Exception arm faults the fiber but does not abort the process —
   * siblings keep stepping and the exit status is retained. An Error
   * propagates to the caller. Afterwards the scheduler must stay
   * usable — a stuck dispatch marker would refuse every subsequent
   * top-level step, so a fresh fiber dispatching cleanly proves the
   * finally cleared it.
   */
  private static void throwDuringDispatch() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber boom = s.newFiber(0);
      clearRunq(s);
      boom.next = Info.block(new ThrowException(), 0, Abi.FUNCTION, "d14e-body", 0, 0, 0, 0);
      addRunq(s, boom);
      boolean first = s.stepCapability(0);
      check(
          "D-014e: body exception faults the fiber",
          first && boom.state == FiberState.DONE && boom.faultMessage() != null
              && s.exitStatus() == Abi.EXIT_FAULT,
          "first=" + first + " state=" + boom.state + " fault=" + boom.faultMessage());
      // The process is not aborted by a fault: siblings keep stepping
      // (runOne Javadoc; stepCapability gates on stopped, not
      // exitStatus). The successor below rides newFiber's single
      // auto-enqueue — no explicit add — runs exactly once, and the
      // exit status is retained.
      Fiber after = s.newFiber(0);
      AtomicInteger runs = new AtomicInteger();
      after.next = Info.block(new CountRuns(runs), 0, Abi.FUNCTION, "d14e-after", 0, 0, 0, 0);
      boolean second = s.stepCapability(0);
      boolean third = s.stepCapability(0);
      check(
          "D-014e: successor runs exactly once, exit retained",
          second && !third && runs.get() == 1 && after.state == FiberState.DONE
              && runqSize(s, 0) == 0 && s.exitStatus() == Abi.EXIT_FAULT,
          "second=" + second + " third=" + third + " runs=" + runs.get()
              + " exit=" + s.exitStatus());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
    Scheduler s2 = new Scheduler(1);
    try {
      Fiber boom = s2.newFiber(0);
      clearRunq(s2);
      boom.next = Info.block(new ThrowError(), 0, Abi.FUNCTION, "d14r-body", 0, 0, 0, 0);
      addRunq(s2, boom);
      boolean propagated = false;
      try {
        s2.stepCapability(0);
      } catch (Error expected) {
        propagated = true;
      }
      check("D-014r: body Error propagates to the caller", propagated, "propagated=" + propagated);
      Fiber after = s2.newFiber(0);
      AtomicInteger runs = new AtomicInteger();
      after.next = Info.block(new CountRuns(runs), 0, Abi.FUNCTION, "d14r-after", 0, 0, 0, 0);
      boolean second = s2.stepCapability(0);
      boolean third = s2.stepCapability(0);
      check(
          "D-014r: scheduler reusable after Error (marker cleared)",
          second && !third && runs.get() == 1 && after.state == FiberState.DONE
              && runqSize(s2, 0) == 0,
          "second=" + second + " third=" + third + " runs=" + runs.get());
    } finally {
      try {
        s2.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Direct-nesting control for the runOne occupied-marker refusal: a
   * body that calls runOne re-entrantly on the same capability with a
   * queued sibling. The nested entry must return without dispatching,
   * preserving the outer marker and the sibling. Fails while nested
   * runOne dispatches the sibling and destroys the outer marker.
   */
  private static void directNestedRunOneRefused() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber runner = s.newFiber(0);
      Fiber sibling = s.newFiber(0);
      clearRunq(s);
      AtomicInteger runnerRuns = new AtomicInteger();
      AtomicInteger siblingRuns = new AtomicInteger();
      sibling.next = Info.block(new CountRuns(siblingRuns), 0, Abi.FUNCTION, "d14n-sib", 0, 0, 0, 0);
      runner.next =
          Info.block(new NestedRunOne(s, 0, sibling, runnerRuns), 0, Abi.FUNCTION, "d14n-body", 0, 0, 0, 0);
      addRunq(s, runner);
      addRunq(s, sibling);
      boolean first = s.stepCapability(0);
      check(
          "D-014n: direct nested runOne refused, outer intact",
          first && runnerRuns.get() == 1 && siblingRuns.get() == 0 && runqSize(s, 0) == 1,
          "first=" + first + " runnerRuns=" + runnerRuns.get()
              + " siblingRuns=" + siblingRuns.get());
      boolean second = s.stepCapability(0);
      check(
          "D-014n: sibling dispatches after",
          second && siblingRuns.get() == 1 && sibling.state == FiberState.DONE
              && runqSize(s, 0) == 0,
          "second=" + second + " siblingRuns=" + siblingRuns.get());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Public-entry controls: nested s.step() and cross-cap
   * stepCapability(1) from a dispatching body must both be refused
   * with queues and carrier bindings unchanged. The cross-cap case
   * additionally proves the outer cap is never unbound by the
   * refused entry.
   */
  private static void nestedPublicEntriesRefused() {
    Scheduler s = new Scheduler(2);
    try {
      Fiber runnerA = s.newFiber(0);
      Fiber siblingA = s.newFiber(0);
      clearRunq(s);
      AtomicInteger runsA = new AtomicInteger();
      AtomicInteger runsSibA = new AtomicInteger();
      AtomicBoolean refusedA = new AtomicBoolean();
      siblingA.next = Info.block(new CountRuns(runsSibA), 0, Abi.FUNCTION, "d14p-sib", 0, 0, 0, 0);
      runnerA.next =
          Info.block(new NestedPublicEntry(s, 0, runsA, refusedA), 0, Abi.FUNCTION, "d14p-body", 0, 0, 0, 0);
      addRunq(s, runnerA);
      addRunq(s, siblingA);
      boolean first = s.stepCapability(0);
      check(
          "D-014p: nested step() refused, sibling untouched",
          first && refusedA.get() && runsA.get() == 1 && runsSibA.get() == 0
              && runqSize(s, 0) == 1
              && s.caps.get(0).carrier == Thread.currentThread(),
          "first=" + first + " refused=" + refusedA.get());
      boolean second = s.stepCapability(0);
      check(
          "D-014p: siblingA dispatches after",
          second && runsSibA.get() == 1 && siblingA.state == FiberState.DONE,
          "second=" + second + " runs=" + runsSibA.get());
      Fiber runnerB = s.newFiber(0);
      Fiber siblingB = s.newFiber(1);
      clearRunq(s);
      AtomicInteger runsB = new AtomicInteger();
      AtomicInteger runsSibB = new AtomicInteger();
      AtomicBoolean refusedB = new AtomicBoolean();
      siblingB.next = Info.block(new CountRuns(runsSibB), 0, Abi.FUNCTION, "d14x-sib", 0, 0, 0, 0);
      runnerB.next =
          Info.block(new NestedPublicEntry(s, 1, runsB, refusedB), 0, Abi.FUNCTION, "d14x-body", 0, 0, 0, 0);
      addRunq(s, runnerB);
      addRunq(s, siblingB);
      boolean third = s.stepCapability(0);
      check(
          "D-014x: cross-cap entry refused, outer cap never unbound",
          third && refusedB.get() && runsB.get() == 1 && runsSibB.get() == 0
              && runqSize(s, 1) == 1
              && s.caps.get(0).carrier == Thread.currentThread()
              && s.caps.get(1).carrier == null,
          "third=" + third + " refused=" + refusedB.get());
      boolean fourth = s.stepCapability(1);
      check(
          "D-014x: siblingB dispatches after",
          fourth && runsSibB.get() == 1 && siblingB.state == FiberState.DONE
              && runqSize(s, 1) == 0,
          "fourth=" + fourth + " runs=" + runsSibB.get());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
      try {
        s.unbindCarrier(1);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * First-action control: a nested runOne on a faulted queued sibling
   * (fault recorded, terminal effects not yet applied) and on a
   * next-null sibling must be refused BEFORE the foreign-fault arm,
   * next defaulting, or any effect — sibling state, next, queue,
   * exitStatus, and carrier unchanged, outer marker surviving. Fails
   * while the arm applies terminal state to the nested target. The
   * follow-up top-level steps then apply the legitimate path.
   */
  private static void nestedFaultedSiblingRefused() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber runner = s.newFiber(0);
      Fiber faulted = s.newFiber(0);
      Fiber bare = s.newFiber(0);
      clearRunq(s);
      AtomicInteger runnerRuns = new AtomicInteger();
      faulted.fault("d14f");
      FiberState faultedState = faulted.state;
      int exitBefore = s.exitStatus();
      runner.next =
          Info.block(new NestedFaulted(s, faulted, bare, runnerRuns), 0, Abi.FUNCTION, "d14g-body", 0, 0, 0, 0);
      addRunq(s, runner);
      addRunq(s, faulted);
      addRunq(s, bare);
      boolean first = s.stepCapability(0);
      check(
          "D-014g: nested faulted/next-null entries refused without effects",
          first && runnerRuns.get() == 1
              && faulted.state == faultedState && "d14f".equals(faulted.faultMessage())
              && bare.next == null
              && runqSize(s, 0) == 2
              && s.exitStatus() == exitBefore
              && s.caps.get(0).carrier == Thread.currentThread(),
          "first=" + first + " faultedState=" + faulted.state
              + " bareNext=" + bare.next + " exit=" + s.exitStatus());
      boolean second = s.stepCapability(0);
      check(
          "D-014g: faulted sibling settles through the legitimate path",
          second && faulted.state == FiberState.DONE && s.exitStatus() == Abi.EXIT_FAULT,
          "second=" + second + " state=" + faulted.state);
      boolean third = s.stepCapability(0);
      check(
          "D-014g: bare sibling dispatches after",
          third && bare.state == FiberState.DONE && runqSize(s, 0) == 0,
          "third=" + third + " state=" + bare.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  private static void addRunq(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      // Remove-then-add: idempotent like the scheduler API.
      s.caps.get(f.capId).runq.remove(f);
      s.caps.get(f.capId).runq.addLast(f);
      f.runQueueCap = f.capId;
    }
  }

  private static int runqSize(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      return s.caps.get(cap).runq.size();
    }
  }

  /** Body for the D-014 repro: posts a real inbox throwTo to SELF, CONTINUEs. */
  private static final class PostToSelf extends Code {
    private final Scheduler s;
    private final Fiber sender;
    private final HsException ex;
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14-body", 0, 0, 0, 0);

    PostToSelf(Scheduler s, Fiber sender, HsException ex, AtomicInteger runs) {
      this.s = s;
      this.sender = sender;
      this.ex = ex;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      s.postToOwner(f, new MessageThrowTo(f, sender, ex, true));
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the queued-before-dispatch control: must never run. */
  private static final class DoneIfRun extends Code {
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14q-body", 0, 0, 0, 0);

    DoneIfRun(AtomicInteger runs) {
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the YIELD control: yields once, then DONEs. */
  private static final class YieldOnce extends Code {
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14y-body", 0, 0, 0, 0);

    YieldOnce(AtomicInteger runs) {
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      int n = runs.incrementAndGet();
      if (n == 1) {
        f.next = self;
        return Abi.YIELD;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the blocked-target control: throwTo another fiber, then DONE. */
  private static final class PostToOther extends Code {
    private final Scheduler s;
    private final Fiber target;
    private final Fiber sender;
    private final HsException ex;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14b-body", 0, 0, 0, 0);
    private final Info done = Info.block(new Done(), 0, Abi.FUNCTION, "d14b-d", 0, 0, 0, 0);
    private boolean posted;

    PostToOther(Scheduler s, Fiber target, Fiber sender, HsException ex) {
      this.s = s;
      this.target = target;
      this.sender = sender;
      this.ex = ex;
    }

    @Override
    public int run(int label, Fiber f) {
      if (!posted) {
        posted = true;
        s.postToOwner(target, new MessageThrowTo(target, sender, ex, true));
        f.next = done;
        return Abi.CONTINUE;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the DONE-terminal boundary: post to self, then DONE at once. */
  private static final class PostThenDone extends Code {
    private final Scheduler s;
    private final Fiber target;
    private final Fiber sender;
    private final HsException ex;
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14t-body", 0, 0, 0, 0);

    PostThenDone(Scheduler s, Fiber target, Fiber sender, HsException ex, AtomicInteger runs) {
      this.s = s;
      this.target = target;
      this.sender = sender;
      this.ex = ex;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      s.postToOwner(target, new MessageThrowTo(target, sender, ex, true));
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the refusal case: re-enter stepCapability mid-dispatch. */
  private static final class ReentrantStep extends Code {
    private final Scheduler s;
    private final AtomicInteger runs;
    private final AtomicBoolean nestedRefused;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14r-body", 0, 0, 0, 0);

    ReentrantStep(Scheduler s, AtomicInteger runs, AtomicBoolean nestedRefused) {
      this.s = s;
      this.runs = runs;
      this.nestedRefused = nestedRefused;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      nestedRefused.set(!s.stepCapability(0));
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Trivial DONE body with a run counter. */
  private static final class CountRuns extends Code {
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14c-body", 0, 0, 0, 0);

    CountRuns(AtomicInteger runs) {
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body that throws a Java Exception mid-dispatch. */
  private static final class ThrowException extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14e-throw", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      throw new RuntimeException("d14e");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body that throws a Java Error mid-dispatch. */
  private static final class ThrowError extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14r-throw", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      throw new Error("d14r");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the direct-nesting control: call runOne re-entrantly. */
  private static final class NestedRunOne extends Code {
    private final Scheduler s;
    private final int capId;
    private final Fiber sibling;
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14n-body", 0, 0, 0, 0);

    NestedRunOne(Scheduler s, int capId, Fiber sibling, AtomicInteger runs) {
      this.s = s;
      this.capId = capId;
      this.sibling = sibling;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      s.runOne(s.caps.get(capId), sibling);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Body for the public-entry controls: nested s.step() (mode 0) or
   * cross-cap s.stepCapability(1) (mode 1) from a dispatching body.
   */
  private static final class NestedPublicEntry extends Code {
    private final Scheduler s;
    private final int mode;
    private final AtomicInteger runs;
    private final AtomicBoolean refused;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14p-body", 0, 0, 0, 0);

    NestedPublicEntry(Scheduler s, int mode, AtomicInteger runs, AtomicBoolean refused) {
      this.s = s;
      this.mode = mode;
      this.runs = runs;
      this.refused = refused;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      boolean r = (mode == 0) ? s.step() : s.stepCapability(1);
      refused.set(!r);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the first-action control: nested runOne on two queued siblings. */
  private static final class NestedFaulted extends Code {
    private final Scheduler s;
    private final Fiber faulted;
    private final Fiber bare;
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14g-body", 0, 0, 0, 0);

    NestedFaulted(Scheduler s, Fiber faulted, Fiber bare, AtomicInteger runs) {
      this.s = s;
      this.faulted = faulted;
      this.bare = bare;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      s.runOne(s.caps.get(0), faulted);
      s.runOne(s.caps.get(0), bare);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class CountingHandler extends Code {
    final AtomicBoolean saw;
    final AtomicInteger runs;
    final Object expectedPayload;
    final AtomicBoolean payloadOk = new AtomicBoolean();
    final AtomicBoolean raisedClear = new AtomicBoolean();
    Info self;

    CountingHandler(AtomicBoolean saw, AtomicInteger runs, Object expectedPayload) {
      this.saw = saw;
      this.runs = runs;
      this.expectedPayload = expectedPayload;
    }

    @Override
    public int run(int label, Fiber f) {
      // USER catch# delivers payload(), not the HsException wrapper;
      // installHandler already cleared raised/deliveringAsync (a
      // raised != null observation after catch is impossible).
      saw.set(!(f.r[0] instanceof HsException));
      payloadOk.set(expectedPayload.equals(f.r[0]));
      raisedClear.set(f.raised == null && !f.deliveringAsync);
      runs.incrementAndGet();
      // RETURN runs the MaskFrame restore then Stop; DONE here would
      // skip Stop and never settle the fiber normally.
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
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
}
