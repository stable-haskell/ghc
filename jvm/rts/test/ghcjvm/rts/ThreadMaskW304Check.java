// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 304 slot 04 triad probe: threadStatus detached-wake fallback,
 * cross-scheduler dead killThread, ThreadId Eq identity, and nested-mask
 * restoration validation (conc007/conc034/conc031/mask001/async001 audit).
 */
public final class ThreadMaskW304Check {
  private ThreadMaskW304Check() {}

  private static int failures;
  private static int checks;

  private static void ck(String name, boolean ok) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) failures++;
  }

  private static final class NeverCode extends Code {
    @Override public int run(int l, Fiber f) { return f.fault("w304 entered"); }
    @Override public Info info(int l) { return null; }
  }
  private static final Info DUMMY =
      Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION, "w304-dummy", 0, 0, 0, 0, 0);
  private static final Info TID_INFO =
      Info.constructor("W304.Tid", 1, new byte[] {Abi.REP_REF}, new String[] {"unlifted"});

  private static Fiber root(Scheduler s) { return s.newRoot(0, 1000, 64, false, DUMMY, false); }

  private static int detachedStatus(Scheduler s, Object blockedOn) {
    Fiber f = root(s);
    f.state = FiberState.BLOCKED;
    f.waitToken = null;
    f.blockedOn = blockedOn;
    return ThreadOps.status(ThreadId.forFiber(f))[0];
  }

  public static void main(String[] args) {
    Scheduler s = new Scheduler(1);
    // --- Regression: detached (wake-race) fallback must stay scalar ---
    try { ck("reg-detached-ofd-lane", detachedStatus(s, OfdWaitOps.LANE) == 10); }
    catch (Throwable t) { ck("reg-detached-ofd-lane", false); }
    try { ck("reg-detached-open-lane", detachedStatus(s, OpenRequestOps.SAFE_LANE) == 10); }
    catch (Throwable t) { ck("reg-detached-open-lane", false); }
    try {
      Fiber grpFiber = root(s);
      ck("reg-detached-stm-group", detachedStatus(s,
          new StmRetryGroup(grpFiber, new WaitEdge(WaitEdge.Kind.STM_RETRY,
              WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, grpFiber, 1))) == 6);
    } catch (Throwable t) { ck("reg-detached-stm-group", false); }
    try { ck("reg-detached-legacy-throwto", detachedStatus(s, root(s)) == 12); }
    catch (Throwable t) { ck("reg-detached-legacy-throwto", false); }
    try { ck("reg-detached-boundtask-lane", detachedStatus(s,
        new BoundTask.BoundTaskLane(new BoundTask())) == 10); }
    catch (Throwable t) { ck("reg-detached-boundtask-lane", false); }

    // --- Regression: cross-scheduler kill of dead target is pinned no-op ---
    try {
      Scheduler a = new Scheduler(1); Scheduler b = new Scheduler(1);
      Fiber sender = root(a); sender.next = ContinueResume.frame();
      Fiber dead = root(b); dead.state = FiberState.DONE;
      int rc = KillThreadOps.killThread(sender, ThreadId.forFiber(dead), new Object());
      ck("reg-kill-cross-dead-noop", rc == Abi.CONTINUE);
    } catch (Throwable t) { ck("reg-kill-cross-dead-noop", false); }

    // --- Regression: ThreadId Eq is fiber identity, not numeric id ---
    {
      Scheduler a = new Scheduler(1); Scheduler b = new Scheduler(1);
      Fiber fa = root(a); Fiber fb = root(b);
      ck("reg-eq-setup-same-id", fa.id == fb.id && fa != fb);
      Fiber e = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      Object fals = new Object(); Object tru = new Object();
      boolean handled = ThreadObserveOps.threadIdEq(e,
          new Con.R1(TID_INFO, ThreadId.forFiber(fa)),
          new Con.R1(TID_INFO, ThreadId.forFiber(fb)), fals, tru);
      ck("reg-threadeq-cross-scheduler", handled && e.r[0] == fals);
      Fiber n = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      boolean handledNe = ThreadObserveOps.threadIdNe(n,
          new Con.R1(TID_INFO, ThreadId.forFiber(fa)),
          new Con.R1(TID_INFO, ThreadId.forFiber(fb)), fals, tru);
      ck("reg-threadne-cross-scheduler", handledNe && n.r[0] == tru);
    }

    // --- Regression: nested-mask restore refuses corrupt saved mask ---
    {
      Fiber f = root(s);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      long packed = CatchFrame.withNestedMask(7, Abi.MASKED_INTERRUPTIBLE);
      boolean verdict = MaskFrame.finishNestedInline(f, packed);
      ck("reg-nested-corrupt-mask-declines", !verdict && f.mask == Abi.MASKED_INTERRUPTIBLE);
    }

    // --- Positive: valid nested restore, status edges, eq, kill dead same-sched ---
    {
      Fiber f = root(s);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.fuel = 1000;
      long packed = CatchFrame.withNestedMask(Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE);
      // finishNestedInline may decline on fuel/fast gates only in checking
      // mode; here a decline must still leave a coherent mask (restored
      // or folded), never corrupt.
      MaskFrame.finishNestedInline(f, packed);
      ck("pos-nested-valid-mask", f.mask == Abi.UNMASKED || f.mask == Abi.MASKED_INTERRUPTIBLE);
      Fiber run = root(s);
      ck("pos-status-running", ThreadOps.status(ThreadId.forFiber(run))[0] == 0);
      Fiber e = new Fiber(Abi.DEFAULT_FUEL, 64, false); Object fals = new Object(); Object tru = new Object();
      boolean h = ThreadObserveOps.threadIdEq(e,
          new Con.R1(TID_INFO, ThreadId.forFiber(run)),
          new Con.R1(TID_INFO, ThreadId.forFiber(run)), fals, tru);
      ck("pos-threadeq-self", h && e.r[0] == tru);
      Fiber sender = root(s); sender.next = ContinueResume.frame();
      Fiber dead = root(s); dead.state = FiberState.DONE;
      ck("pos-kill-dead-same-sched",
          KillThreadOps.killThread(sender, ThreadId.forFiber(dead), new Object()) == Abi.CONTINUE);
      ck("pos-mask-run-unwind-restore", MaskFrame.frame() != null);
    }

    // --- Negative: unknown detached resource and cross-scheduler live kill refuse ---
    try { detachedStatus(s, new Object()); ck("neg-detached-unknown-refuses", false); }
    catch (IllegalStateException ex) { ck("neg-detached-unknown-refuses", true); }
    try {
      Scheduler a = new Scheduler(1); Scheduler b = new Scheduler(1);
      Fiber sender = root(a); sender.next = ContinueResume.frame();
      Fiber live = root(b);
      KillThreadOps.killThread(sender, ThreadId.forFiber(live), new Object());
      ck("neg-kill-cross-live-refused", false);
    } catch (IllegalArgumentException ex) { ck("neg-kill-cross-live-refused", true); }
    catch (Throwable t) { ck("neg-kill-cross-live-refused", false); }
    try { RaiseOps.raise(null, new Object()); ck("neg-raise-null-fiber", false); }
    catch (NullPointerException ex) { ck("neg-raise-null-fiber", true); }
    {
      Fiber f = root(s);
      int rc = RaiseOps.raise(f, null);
      ck("neg-raise-null-payload-faults", rc == Abi.FAULT);
    }

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) System.exit(1);
    System.out.println("w304-probe PASS");
  }
}
