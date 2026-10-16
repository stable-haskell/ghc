// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * R5 correction 3: asynchronous unwind through a {@link MaskFrame} must
 * APPLY the saved mask to the exceptional continuation (pinned
 * {@code rts/RaiseAsync.c} mask arms; the same copy-then-apply shape as
 * {@code StmCatchOps.restartOuter}), not merely suspend the frame.
 *
 * <p>Discriminates the retained delta, which suspends without applying: an
 * intermediate mask above the catch is then invisible to the handler-entry
 * rule, so a {@code DONE} handler observes the delivery mask instead of
 * the prior, and a {@code RETURN} handler restores the wrong mask.
 */
public final class R5CorrAsyncMaskCheck {
  private R5CorrAsyncMaskCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private record Box(long value) {}

  private static int mapped(int mask) {
    return mask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : mask;
  }

  /**
   * RF-1 style, mirroring {@code AsyncCheck}: {@link Scheduler#newFiber}
   * then dequeue. {@code yieldToScheduler} is cleared so the corpus still
   * drives {@link Dispatcher#run} without a scheduler bounce.
   */
  private static Fiber registeredForDispatcher(Scheduler s) {
    Fiber f = MVarCheck.newUnqueued(s, 0);
    f.yieldToScheduler = false;
    return f;
  }

  private static final class DoneHandler extends Code {
    Info self;
    boolean saw;
    int entryMask = -1;

    @Override
    public int run(int label, Fiber f) {
      saw = !(f.r[0] instanceof HsException);
      entryMask = f.mask;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class ReturnHandler extends Code {
    Info self;
    boolean saw;
    int entryMask = -1;

    @Override
    public int run(int label, Fiber f) {
      saw = !(f.r[0] instanceof HsException);
      entryMask = f.mask;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Never runs when delivery preempts; a DONE that exposes lost delivery. */
  private static final class DoneBlock extends Code {
    final Info self = Info.block(this, 0, Abi.FUNCTION, "r5corr-driver", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void doneHandlers() {
    int[] priors = {Abi.UNMASKED, Abi.MASKED_UNINTERRUPTIBLE, Abi.MASKED_INTERRUPTIBLE};
    for (int prior : priors) {
      // A stale catch word must not leak in: the raise mask at the catch
      // is the applied intermediate mask (prior), never this word.
      int staleSave = prior == Abi.UNMASKED ? Abi.MASKED_UNINTERRUPTIBLE : Abi.UNMASKED;
      Scheduler sched = new Scheduler(1);
      Fiber f = registeredForDispatcher(sched);
      AsyncHarness h = f.asyncHarness;
      f.mask = Abi.UNMASKED;
      f.pushInfo(Stop.frame(0, 1));
      DoneHandler handler = new DoneHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "r5corr-done", 0, 1, 0, 0);
      CatchFrame.push(f, handler.self, staleSave);
      MaskFrame.push(f, prior);
      Object payload = new Box(800 + prior);
      h.throwTo(f, new HsException(HsException.USER, payload), "r5corr-done");
      f.next = new DoneBlock().self;
      int status = Dispatcher.run(f);
      String tag = "done prior=" + prior + " saved=" + staleSave;
      check(tag + " delivers DONE", handler.saw && status == Abi.DONE);
      check(tag + " entry=" + mapped(prior) + " actual=" + handler.entryMask,
          handler.entryMask == mapped(prior));
      check(tag + " post-mask=" + mapped(prior) + " actual=" + f.mask,
          f.mask == mapped(prior));
    }
  }

  private static void returnHandlers() {
    int[] priors = {Abi.UNMASKED, Abi.MASKED_UNINTERRUPTIBLE, Abi.MASKED_INTERRUPTIBLE};
    for (int prior : priors) {
      int staleSave = prior == Abi.UNMASKED ? Abi.MASKED_UNINTERRUPTIBLE : Abi.UNMASKED;
      Scheduler sched = new Scheduler(1);
      Fiber f = registeredForDispatcher(sched);
      AsyncHarness h = f.asyncHarness;
      f.mask = Abi.UNMASKED;
      f.pushInfo(Stop.frame(0, 1));
      ReturnHandler handler = new ReturnHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "r5corr-return", 0, 1, 0, 0);
      CatchFrame.push(f, handler.self, staleSave);
      MaskFrame.push(f, prior);
      Object payload = new Box(900 + prior);
      h.throwTo(f, new HsException(HsException.USER, payload), "r5corr-return");
      f.next = new DoneBlock().self;
      int status = Dispatcher.run(f);
      String tag = "return prior=" + prior + " saved=" + staleSave;
      check(tag + " delivers DONE", handler.saw && status == Abi.DONE);
      check(tag + " entry=" + mapped(prior) + " actual=" + handler.entryMask,
          handler.entryMask == mapped(prior));
      check(tag + " post-mask=" + prior + " actual=" + f.mask, f.mask == prior);
      check(tag + " payload delivered", f.r[0] == payload);
    }
  }

  public static void main(String[] args) {
    doneHandlers();
    returnHandlers();
    System.out.println("r5corr-async-mask " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
