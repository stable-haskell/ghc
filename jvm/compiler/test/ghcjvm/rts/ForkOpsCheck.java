// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/** Focused configured-fork and child-dispatch checks. */
public final class ForkOpsCheck {
  private static int checks;

  private ForkOpsCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final class RootCode extends Code {
    @Override public int run(int label, Fiber fiber) { return Abi.DONE; }
    @Override public Info info(int label) { return ROOT; }
  }

  private static final class ActionCode extends Code {
    private final AtomicInteger calls;
    private ActionCode(AtomicInteger calls) { this.calls = calls; }
    @Override public int run(int label, Fiber fiber) {
      calls.incrementAndGet();
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return actionInfo(this); }
  }

  private static final RootCode ROOT_CODE = new RootCode();
  private static final Info ROOT = Info.blockWithFormal(
      ROOT_CODE, 0, Abi.FUNCTION, "fork-check-root", 0, 0, 0, 0, 0);

  private static Info actionInfo(Code code) {
    // The fork action has one logical VOID State# argument and no lane args.
    return Info.blockWithFormal(code, 0, Abi.FUNCTION, "fork-check-action", 0, 0, 1, 0, 0);
  }

  private static Pap action(AtomicInteger calls) {
    return Pap.ofFunction(actionInfo(new ActionCode(calls)));
  }

  private static Fiber parent(Scheduler scheduler) {
    Fiber root = scheduler.newRoot(0, 1000, 64, true, ROOT, false);
    check("parent-ready-dequeued", scheduler.takeNext(scheduler.caps.get(0)) == root);
    return root;
  }

  private static void runOne(Scheduler scheduler, Fiber child) {
    check("child-is-next-on-capability", scheduler.caps.get(child.capId).runq.peekFirst() == child);
    check("child-dispatched", scheduler.stepCapability(child.capId));
    check("child-done", child.state == FiberState.DONE);
  }

  private static int[] sizes(Scheduler scheduler) {
    int[] sizes = new int[scheduler.caps.size()];
    for (int i = 0; i < sizes.length; i++) {
      sizes[i] = scheduler.caps.get(i).runnable();
    }
    return sizes;
  }

  private static boolean unchanged(Scheduler scheduler, int fibers, int[] runq, int trace) {
    if (scheduler.fibersSnapshot().size() != fibers || scheduler.trace.size() != trace) {
      return false;
    }
    for (int i = 0; i < runq.length; i++) {
      if (scheduler.caps.get(i).runnable() != runq[i]) {
        return false;
      }
    }
    return true;
  }

  private static void configuredChildren() {
    Scheduler scheduler = new Scheduler(1);
    Fiber parent = parent(scheduler);
    parent.deviceErrno = 41;
    parent.label = new ByteArray(1);
    parent.enqueueAsync(new AsyncReq(77,
        new HsException(HsException.USER, "parent-pending"), "fork-check"));
    for (int mask : List.of(Abi.UNMASKED, Abi.MASKED_UNINTERRUPTIBLE,
        Abi.MASKED_INTERRUPTIBLE)) {
      parent.mask = mask;
      AtomicInteger calls = new AtomicInteger();
      ThreadId id = ForkOps.fork(parent, action(calls));
      Fiber child = id.fiber;
      check("canonical-threadid-" + mask,
          child.threadId == id && id.fiber == child && id.id == child.id);
      check("inherited-mask-" + mask, child.mask == mask);
      check("plain-cap-and-flags-" + mask,
          child.capId == 0 && !child.capabilityLocked && !child.osBound);
      check("fresh-child-state-" + mask,
          child.state == FiberState.RUNNING && child.next != null && child.readHandoffRef(0) != null
              && child.yieldToScheduler && child.asyncHarness == scheduler.caps.get(0).async
              && child.label == null && child.deviceErrno == 0
              && child.blockedOn == null && child.waitToken == null
              && child.deferredAsync == null && child.deferredLostToken == null
              && child.raised == null && !child.deliveringAsync
              && child.pendingAsyncCount() == 0 && child.stackDepthRefs() == 1);
      runOne(scheduler, child);
      check("action-applied-once-" + mask, calls.get() == 1);
      check("parent-state-preserved-" + mask,
          parent.mask == mask && parent.deviceErrno == 41 && parent.faultMessage() == null
              && parent.pendingAsyncCount() == 1);
    }
  }

  private static void unsignedForkOnAndInheritance() {
    Scheduler scheduler = new Scheduler(3);
    Fiber parent = parent(scheduler);
    long[] cpus = {-1L, Long.MIN_VALUE, Long.MAX_VALUE,
        Long.MIN_VALUE + 1, Long.MIN_VALUE + 2, Long.MAX_VALUE - 1};
    int[] expected = {0, 2, 1, 0, 1, 0};
    Fiber capOne = null;
    for (int i = 0; i < cpus.length; i++) {
      ThreadId id = ForkOps.forkOn(parent, cpus[i], action(new AtomicInteger()));
      Fiber child = id.fiber;
      check("unsigned-cap-" + i, child.capId == expected[i]);
      check("forkon-lock-and-unbound-" + i, child.capabilityLocked && !child.osBound);
      if (i == 2) capOne = child;
    }
    check("forkon-child-present", capOne != null);
    check("forkon-parent-cap-one-dequeued", scheduler.takeNext(scheduler.caps.get(1)) == capOne);
    capOne.mask = Abi.MASKED_INTERRUPTIBLE;
    ThreadId plain = ForkOps.fork(capOne, action(new AtomicInteger()));
    check("plain-inherits-parent-cap", plain.fiber.capId == 1);
    check("plain-clears-affinity", !plain.fiber.capabilityLocked && !plain.fiber.osBound);
    check("plain-inherits-parent-mask", plain.fiber.mask == Abi.MASKED_INTERRUPTIBLE);
  }

  private static void refusalsAndChildFault() {
    Scheduler owner = new Scheduler(1);
    Fiber parent = parent(owner);
    Scheduler foreignScheduler = new Scheduler(1);
    Fiber foreign = parent(foreignScheduler);
    int ownerFibers = owner.fibersSnapshot().size();
    int[] ownerRunq = sizes(owner);
    int ownerTrace = owner.trace.size();
    boolean nullParent = false;
    try { ForkOps.fork(null, action(new AtomicInteger())); }
    catch (IllegalArgumentException expected) { nullParent = true; }
    check("null-parent-refused", nullParent);
    boolean foreignParent = false;
    try { ForkOps.spawn(owner, foreign, action(new AtomicInteger()), 0, false); }
    catch (IllegalArgumentException expected) { foreignParent = true; }
    check("foreign-parent-refused", foreignParent);
    check("refusal-before-owner-mutation",
        unchanged(owner, ownerFibers, ownerRunq, ownerTrace));
    check("foreign-owner-untouched",
        foreignScheduler.fibersSnapshot().size() == 1 && foreignScheduler.trace.size() == 1);
    boolean nullAction = false;
    try { ForkOps.fork(parent, null); }
    catch (IllegalArgumentException expected) { nullAction = true; }
    check("null-action-refused", nullAction);
    check("null-action-before-mutation", unchanged(owner, ownerFibers, ownerRunq, ownerTrace));

    ThreadId malformed = ForkOps.fork(parent, new Object());
    check("nonnull-malformed-action-published", malformed != null && malformed.fiber.faultMessage() == null);
    check("malformed-action-child-dispatched", owner.stepCapability(0));
    check("malformed-action-faults-child-only",
        malformed.fiber.state == FiberState.DONE && malformed.fiber.faultMessage() != null
            && parent.faultMessage() == null);
  }

  /** Test-only bridge using a fresh three-capability Scheduler and no other carrier. */
  public static long runCompiledEntry(Info entry, long... wordArgs) {
    Scheduler scheduler = new Scheduler(3);
    Fiber root = scheduler.newRoot(0, 100_000, 1000, true, entry, false);
    root.popR();
    root.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < wordArgs.length; i++) {
      root.writeHandoffWord(i, wordArgs[i]);
    }
    Throwable primary = null;
    try {
      boolean complete = false;
      for (int round = 0; round < 500; round++) {
        for (int cap = 0; cap < scheduler.caps.size(); cap++) {
          scheduler.stepCapability(cap);
        }
        List<Fiber> fibers = scheduler.fibersSnapshot();
        if (fibers.size() == 2 && fibers.stream().allMatch(f -> f.state == FiberState.DONE)) {
          complete = true;
          break;
        }
      }
      List<Fiber> fibers = scheduler.fibersSnapshot();
      check("compiled-entry-and-child-done", complete && fibers.size() == 2
          && fibers.stream().allMatch(f -> f.state == FiberState.DONE
              && f.faultMessage() == null && f.raised == null));
      return root.readHandoffWord(0);
    } catch (RuntimeException | Error failure) {
      primary = failure;
      throw failure;
    } finally {
      for (int cap = 0; cap < scheduler.caps.size(); cap++) {
        scheduler.unbindCarrier(cap);
      }
      try {
        scheduler.shutdown();
      } catch (RuntimeException | Error cleanup) {
        if (primary != null) primary.addSuppressed(cleanup);
        else throw cleanup;
      }
    }
  }

  public static void main(String[] args) {
    configuredChildren();
    unsignedForkOnAndInheritance();
    refusalsAndChildFault();
    System.out.println("fork-ops-check PASS " + checks);
  }
}
