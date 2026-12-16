// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W310 audit: fail-closed stage-label guards on the small resume/capture
 * frames (RaiseResume, ReEnter, CaptureFrame, UnderflowFrame) and folded
 * nested-mask restore on the CatchFrame normal-return pops
 * (popFromReturnPoint, popCompiledLazy2/WideInline), mirroring the bounced
 * ExceptionFamily.popCatchNoExc leg. Regression legs failed pre-fix:
 * corrupt labels returned RAISE/ENTER/RETURN (CaptureFrame also popped a
 * live frame, UnderflowFrame also consumed the segment link) and folded
 * lazy pops left the nested mask installed past the catch region.
 */
public final class ContinuationCatchW310Check {
  private ContinuationCatchW310Check() {}

  private static int failures;

  private static void ck(String name, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) {
      failures++;
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 16384, false);
  }

  private static final class Pop extends Code {
    final Info self = Info.block(this, 0, Abi.RETURN_POINT, "<w310-pop>", 0, 0, 0, 0);

    @Override public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  private static final class HandlerEntry extends Code {
    final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<w310-handler>", 0, 3, 3, 0, 0);

    @Override public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return self;
    }
  }

  private static final class Pass extends Code {
    static final Info FRAME =
        Info.block(new Pass(), 0, Abi.RETURN_POINT, "w310-pass", 0, 0, 0, 0);

    @Override public int run(int label, Fiber f) {
      f.popR();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static void spillOnce(Fiber f) {
    while (f.topInfo() != UnderflowFrame.frame()) {
      if (!f.reserve(0, 1)) {
        throw new AssertionError("setup reserve failed");
      }
      if (f.topInfo() == UnderflowFrame.frame()) {
        break;
      }
      f.pushInfo(Pass.FRAME);
    }
  }

  private static void labelGuards() {
    // Regression: RaiseResume ignored the stage label entirely.
    {
      Fiber f = fiber();
      Object payload = new Object();
      ck("pos-raise-arms", RaiseOps.raise(f, payload) == Abi.RAISE && f.raised != null);
      ck("reg-raisebadlabel-faults", RaiseResume.frame().code.run(1, f) == Abi.FAULT
          && f.faultMessage() != null && f.faultMessage().contains("raise-resume"));
      ck("pos-raiselabel0-raises", RaiseResume.frame().code.run(0, f) == Abi.RAISE);
      Fiber g = fiber();
      ck("neg-raise-unarmed-faults", RaiseResume.frame().code.run(0, g) == Abi.FAULT);
    }
    // Regression: ReEnter returned ENTER for any label.
    {
      Fiber f = fiber();
      ck("reg-reenterbadlabel-faults", ReEnter.frame().code.run(7, f) == Abi.FAULT
          && f.faultMessage() != null && f.faultMessage().contains("re-enter"));
      ck("pos-reenterlabel0-enter", ReEnter.frame().code.run(0, f) == Abi.ENTER);
    }
    // Regression: CaptureFrame popped a live frame for any label.
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      ck("pos-capture-push", CaptureFrame.push(f));
      int depth = f.stackDepthRefs();
      int st = CaptureFrame.frame().code.run(2, f);
      ck("reg-capturebadlabel-faults-nopop",
          st == Abi.FAULT && f.stackDepthRefs() == depth
              && f.faultMessage() != null && f.faultMessage().contains("capture"));
      ck("pos-capturelabel0-return", CaptureFrame.frame().code.run(0, f) == Abi.RETURN
          && f.stackDepthRefs() == depth - 1);
    }
    // Regression: UnderflowFrame consumed the segment link for any label.
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      spillOnce(f);
      ck("pos-underflow-spilled", f.topInfo() == UnderflowFrame.frame()
          && f.rs[0] instanceof Fiber.SavedSegment);
      int depth = f.stackDepthRefs();
      int st = UnderflowFrame.frame().code.run(1, f);
      ck("reg-underflowbadlabel-faults-nopop",
          st == Abi.FAULT && f.stackDepthRefs() == depth
              && f.rs[0] instanceof Fiber.SavedSegment
              && f.faultMessage() != null && f.faultMessage().contains("underflow"));
      ck("pos-underflowlabel0-return", UnderflowFrame.frame().code.run(0, f) == Abi.RETURN);
    }
    // Pre-existing ContinueResume guard stays intact (sibling precedent).
    {
      Fiber f = fiber();
      ck("pos-continue-badlabel-faults", ContinueResume.frame().code.run(3, f) == Abi.FAULT);
      ck("pos-continue-label0-return", ContinueResume.frame().code.run(0, f) == Abi.RETURN);
    }
  }

  private static void foldedMaskPops() {
    // Regression: popFromReturnPoint discarded the packed word unread.
    {
      Fiber f = fiber();
      Pop pop = new Pop();
      HandlerEntry entry = new HandlerEntry();
      int packed = CatchFrame.withNestedMask((1 << 8) | Abi.UNMASKED,
          Abi.MASKED_INTERRUPTIBLE);
      ck("pos-fold-push", CatchFrame.pushCompiledLazy2WithPop(
          f, entry.self, new Object(), null, packed, pop.self));
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      CatchFrame.popFromReturnPoint(f);
      ck("reg-popreturn-fold-restores", f.mask == Abi.UNMASKED);
    }
    // Regression: inline lazy pop discarded the packed word unread.
    {
      Fiber f = fiber();
      Pop pop = new Pop();
      HandlerEntry entry = new HandlerEntry();
      int packed = CatchFrame.withNestedMask((1 << 8) | Abi.UNMASKED,
          Abi.MASKED_UNINTERRUPTIBLE);
      ck("pos-fold2-push", CatchFrame.pushCompiledLazy2WithPop(
          f, entry.self, new Object(), null, packed, pop.self));
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      CatchFrame.popCompiledLazy2Inline(f, pop.self, f.stackDepthRefs());
      ck("reg-popinline2-fold-restores", f.mask == Abi.UNMASKED);
    }
    // Regression: inline wide pop discarded the packed word unread.
    {
      Fiber f = fiber();
      Pop pop = new Pop();
      HandlerEntry entry = new HandlerEntry();
      int packed = CatchFrame.withNestedMask((1 << 24) | Abi.MASKED_INTERRUPTIBLE,
          Abi.MASKED_UNINTERRUPTIBLE);
      ck("pos-foldwide-push", CatchFrame.pushCompiledLazyWideWithPop(
          f, entry.self, new Object(), null, null, null, 0L, 0L, packed, pop.self));
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      CatchFrame.popCompiledLazyWideInline(f, pop.self, f.stackDepthRefs());
      ck("reg-popinlinewide-fold-restores", f.mask == Abi.MASKED_INTERRUPTIBLE);
    }
    // Positive: non-folded pops never touch the mask.
    {
      Fiber f = fiber();
      Pop pop = new Pop();
      HandlerEntry entry = new HandlerEntry();
      ck("pos-nofold-push", CatchFrame.pushCompiledLazy2WithPop(
          f, entry.self, new Object(), null, (1 << 8) | Abi.UNMASKED, pop.self));
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      CatchFrame.popFromReturnPoint(f);
      ck("pos-nofold-mask-untouched", f.mask == Abi.MASKED_UNINTERRUPTIBLE);
    }
    // Fold encoding round-trips; an unmaskable nested value folds nothing.
    {
      int p = CatchFrame.withNestedMask(0, Abi.MASKED_UNINTERRUPTIBLE);
      ck("pos-fold-encode", CatchFrame.hasNestedMask(p)
          && CatchFrame.nestedMaskValue(p) == Abi.MASKED_UNINTERRUPTIBLE);
      ck("neg-fold-unmasked-ignored",
          CatchFrame.withNestedMask(5, Abi.UNMASKED) == 5
              && !CatchFrame.hasNestedMask(5));
    }
  }

  private static void promptAndRaise() {
    PromptTag a = PromptTag.fresh();
    PromptTag b = PromptTag.fresh();
    ck("pos-tag-identity-distinct", a != b && a != null && b != null);
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      ck("neg-prompt-null-tag-faults", PromptTagOps.prompt(f, null, new Object()) == Abi.FAULT);
      ck("neg-raise-null-payload-faults", RaiseOps.raise(f, null) == Abi.FAULT
          && f.raised == null);
    }
    {
      boolean threw = false;
      try {
        RaiseOps.raise(null, new Object());
      } catch (NullPointerException expected) {
        threw = true;
      }
      ck("neg-raise-null-fiber-throws", threw);
    }
    // Missing prompt converts to the GHC raise; null tag stays a fault.
    {
      Fiber f = fiber();
      f.pushInfo(Stop.frame(0, 0));
      HandlerEntry entry = new HandlerEntry();
      ck("neg-control0-null-tag-faults",
          PromptTagOps.control0(f, null, entry.self) == Abi.FAULT);
      Fiber g = fiber();
      g.pushInfo(Stop.frame(0, 0));
      int st = PromptTagOps.control0(g, PromptTag.fresh(), entry.self);
      ck("pos-control0-missing-prompt-raises", st == Abi.RAISE
          && g.raised != null
          && PromptTagOps.isMissingPromptException(g.raised.payload()));
    }
    // ContinuationOps entry guards fail closed on null capture/action.
    {
      Fiber f = fiber();
      ck("neg-resume-null-capture-faults",
          ContinuationOps.resume(f, null, new HandlerEntry().self) == Abi.FAULT);
      ck("neg-resume-null-action-faults",
          ContinuationOps.resume(f, null, null) == Abi.FAULT);
      ck("neg-control0-null-handler-faults",
          ContinuationOps.control0(f, PromptTag.fresh(), null) == Abi.FAULT);
    }
  }

  public static void main(String[] args) {
    labelGuards();
    foldedMaskPops();
    promptAndRaise();
    System.out.println("failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("w310-cont-catch PASS");
  }
}
