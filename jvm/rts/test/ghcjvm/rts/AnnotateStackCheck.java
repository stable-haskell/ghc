// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused {@code annotateStack#} checks (Goal 0028 writer slice
 * 0028-annotstack, corrected by 0028-annotcorr): frame contract, per-site
 * result geometry, reserve failure, annotation visibility during the inner
 * action, pop after normal return with exact {@code a_reppoly} register
 * passthrough through the real dispatcher, stale-lane and void-geometry
 * dispatcher negatives, pop on exception with the raise intact, nesting order,
 * the {@link AnnotateStackOps} exception-safe bracket, async-suspension
 * packaging shape, and existing-reader coverage (the generic decode arm
 * reports every site, so no shared glue is needed).
 */
public final class AnnotateStackCheck {
  private static int passed;

  private AnnotateStackCheck() {}

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static Fiber checkingFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, true);
  }

  private static void pushStop(Fiber f) {
    pushStop(f, 0, 1);
  }

  private static void pushStop(Fiber f, int words, int refs) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError("stop reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(words, refs));
  }

  /** An inner action that installs the given registers and returns the given status. */
  private static final class ResultAction extends Code {
    final long[] words;
    final Object[] refs;
    final int status;
    final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "resultAction", 0, 0, 0, 0, 0);

    ResultAction(long[] words, Object[] refs, int status) {
      this.words = words;
      this.refs = refs;
      this.status = status;
    }

    @Override
    public int run(int label, Fiber f) {
      System.arraycopy(words, 0, f.w, 0, words.length);
      System.arraycopy(refs, 0, f.r, 0, refs.length);
      return status;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void frameContract() {
    Info frame = AnnotateStackFrame.frame();
    check("frame kind", frame.kind == Abi.RETURN_POINT, frame.kind);
    check("frame name", "<annotate>".equals(frame.name), frame.name);
    check("void site forwards 0W", frame.wordArgs == 0, frame.wordArgs);
    check("void site forwards 0R", frame.refArgs == 0, frame.refArgs);
    check("frame word slots", frame.wordSlots == 0, frame.wordSlots);
    check("frame ref slots", frame.refSlots == 1, frame.refSlots);
    check("frame is a frame", AnnotateStackFrame.isFrame(frame), frame);
    check("null is not a frame", !AnnotateStackFrame.isFrame(null), "null");
    check("mask is not a frame", !AnnotateStackFrame.isFrame(MaskFrame.frame()), "mask");
  }

  private static void perSiteGeometry() {
    check("void site is canonical",
        AnnotateStackFrame.frameFor(0, 0) == AnnotateStackFrame.frame(), "alias");
    Info site = AnnotateStackFrame.frameFor(2, 2);
    check("site kind", site.kind == Abi.RETURN_POINT, site.kind);
    check("site name", "<annotate>".equals(site.name), site.name);
    check("site forwards 2W", site.wordArgs == 2, site.wordArgs);
    check("site forwards 2R", site.refArgs == 2, site.refArgs);
    check("site word slots", site.wordSlots == 0, site.wordSlots);
    check("site ref slots", site.refSlots == 1, site.refSlots);
    check("site shares code", site.code == AnnotateStackFrame.frame().code, site.code);
    check("site is a frame", AnnotateStackFrame.isFrame(site), site);
    Info mixed = AnnotateStackFrame.frameFor(1, 2);
    check("mixed site geometry", mixed.wordArgs == 1 && mixed.refArgs == 2,
        mixed.wordArgs + "W/" + mixed.refArgs + "R");
    try {
      AnnotateStackFrame.frameFor(-1, 0);
      check("negative words refused", false, "accepted");
    } catch (IllegalArgumentException expected) {
      check("negative words refused", expected.getMessage().contains("out of range"),
          expected.getMessage());
    }
    try {
      AnnotateStackFrame.frameFor(0, Abi.REGISTER_CAPACITY + 1);
      check("oversize refs refused", false, "accepted");
    } catch (IllegalArgumentException expected) {
      check("oversize refs refused", expected.getMessage().contains("out of range"),
          expected.getMessage());
    }
    Fiber f = fiber();
    pushStop(f);
    try {
      AnnotateStackFrame.push(f, "ann", 0, -1);
      check("push validates before reserve", false, "accepted");
    } catch (IllegalArgumentException expected) {
      check("push validates before reserve", expected.getMessage().contains("out of range"),
          expected.getMessage());
    }
    check("failed validation leaves stack alone", f.stackDepthRefs() == 1, f.stackDepthRefs());
  }

  private static void pushReserveFailure() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1, false);
    pushStop(f);
    check("push fails without room",
        !AnnotateStackFrame.push(f, "ann"), "accepted");
    check("reserve fault set",
        f.faultMessage() != null && f.faultMessage().contains("stack limit"), f.faultMessage());
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1, false);
    pushStop(g);
    check("site push fails without room",
        !AnnotateStackFrame.push(g, "ann", 2, 2), "accepted");
    check("site reserve fault set",
        g.faultMessage() != null && g.faultMessage().contains("stack limit"), g.faultMessage());
  }

  private static void visibleDuringInnerAction() {
    Fiber f = fiber();
    pushStop(f);
    Object payload = new Object();
    check("push installs frame",
        AnnotateStackFrame.push(f, payload), f.faultMessage());
    check("top is annotate", f.topInfo() == AnnotateStackFrame.frame(), f.topInfo());
    String summary = f.stackSummary();
    check("summary reports frame", summary.contains("<annotate> 0w1r\n"), summary);
    check("slot order info", f.popR() == AnnotateStackFrame.frame(), "info");
    check("slot order payload", f.popR() == payload, "payload");
    check("depth refs back to stop", f.stackDepthRefs() == 1, f.stackDepthRefs());
    check("depth words back to stop", f.stackDepthWords() == 0, f.stackDepthWords());
  }

  private static void dispatcherMixedPassthrough() {
    Fiber f = checkingFiber();
    pushStop(f, 2, 2);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    check("site push installs frame",
        AnnotateStackFrame.push(f, "ann", 2, 2), f.faultMessage());
    Info site = f.topInfo();
    check("installed site geometry", site.wordArgs == 2 && site.refArgs == 2,
        site.wordArgs + "W/" + site.refArgs + "R");
    // The seed 2W/2R reproducer values, now delivered through the dispatcher.
    Object r0 = new Object();
    Object r1 = new Object();
    f.next = new ResultAction(
        new long[] {0x1122334455667788L, -1L}, new Object[] {r0, r1}, Abi.RETURN).self;
    int st = Dispatcher.run(f);
    check("dispatcher completes", st == Abi.DONE, st + " " + f.faultMessage());
    check("word 0 intact", f.w[0] == 0x1122334455667788L, f.w[0]);
    check("word 1 intact", f.w[1] == -1L, f.w[1]);
    check("ref 0 intact", f.r[0] == r0, f.r[0]);
    check("ref 1 intact", f.r[1] == r1, f.r[1]);
    check("ref 2 still null", f.r[2] == null, f.r[2]);
    check("raised still null", f.raised == null, f.raised);
    check("mask untouched", f.mask == Abi.MASKED_INTERRUPTIBLE, f.mask);
    check("stack drained to stop", f.stackDepthRefs() == 0, f.stackDepthRefs());
    check("no word slots leak", f.stackDepthWords() == 0, f.stackDepthWords());
  }

  private static void dispatcherStaleUpperLane() {
    Fiber f = checkingFiber();
    pushStop(f, 2, 2);
    check("site push installs frame",
        AnnotateStackFrame.push(f, "ann", 2, 2), f.faultMessage());
    Info site = f.topInfo();
    Object stale = new Object();
    f.next = new ResultAction(
        new long[] {1L, 2L}, new Object[] {new Object(), new Object(), stale}, Abi.RETURN).self;
    int st = Dispatcher.run(f);
    check("stale lane faults", st == Abi.FAULT, st);
    check("fault names the lane",
        f.faultMessage() != null && f.faultMessage().contains("reference register 2"),
        f.faultMessage());
    check("fault names the frame",
        f.faultMessage() != null && f.faultMessage().contains("<annotate>"), f.faultMessage());
    check("checking fault keeps the frame pending", f.next == site, f.next);
    check("checking fault pops nothing", f.stackDepthRefs() == 3, f.stackDepthRefs());
  }

  private static void dispatcherVoidRejectsLive() {
    Fiber f = checkingFiber();
    pushStop(f, 0, 1);
    check("void push installs frame",
        AnnotateStackFrame.push(f, "ann"), f.faultMessage());
    Object live = new Object();
    f.next = new ResultAction(new long[0], new Object[] {live}, Abi.RETURN).self;
    int st = Dispatcher.run(f);
    check("void site rejects a live lane", st == Abi.FAULT, st);
    check("fault names lane zero",
        f.faultMessage() != null && f.faultMessage().contains("reference register 0"),
        f.faultMessage());
    check("fault names the frame",
        f.faultMessage() != null && f.faultMessage().contains("<annotate>"), f.faultMessage());
  }

  private static void poppedOnException() {
    Fiber f = fiber();
    pushStop(f);
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    Object payload = new Object();
    check("push installs frame",
        AnnotateStackFrame.push(f, payload), f.faultMessage());
    HsException raised = new HsException(HsException.USER, new Object());
    f.raise(raised);
    int st = AnnotateStackFrame.frame().code.unwind(f);
    check("unwind propagates", st == Abi.RAISE, st);
    check("raised intact", f.raised == raised, f.raised);
    check("mask untouched", f.mask == Abi.MASKED_UNINTERRUPTIBLE, f.mask);
    check("depth refs back to stop", f.stackDepthRefs() == 1, f.stackDepthRefs());
    check("depth words back to stop", f.stackDepthWords() == 0, f.stackDepthWords());
    check("summary drops frame", !f.stackSummary().contains("<annotate>"), f.stackSummary());
  }

  private static void nestingOrder() {
    Fiber f = fiber();
    pushStop(f);
    Object outer = "outer";
    Object inner = "inner";
    check("push outer", AnnotateStackFrame.push(f, outer), f.faultMessage());
    check("push inner", AnnotateStackFrame.push(f, inner, 0, 1), f.faultMessage());
    check("top is a site frame", AnnotateStackFrame.isFrame(f.topInfo()), f.topInfo());
    String both = f.stackSummary();
    int innerAt = both.indexOf("<annotate> 0w1r\n");
    int outerAt = both.indexOf("<annotate> 0w1r\n", innerAt + 1);
    check("both frames walk", innerAt >= 0 && outerAt > innerAt, both);
    check("inner returns", AnnotateStackFrame.frame().code.run(0, f) == Abi.RETURN, "no");
    String rest = f.stackSummary();
    check("outer remains", rest.contains("<annotate> 0w1r\n"), rest);
    check("exactly one left", rest.indexOf("<annotate>") == rest.lastIndexOf("<annotate>"), rest);
    check("top still annotate", f.topInfo() == AnnotateStackFrame.frame(), f.topInfo());
    check("outer returns", AnnotateStackFrame.frame().code.run(0, f) == Abi.RETURN, "no");
    check("depth refs back to stop", f.stackDepthRefs() == 1, f.stackDepthRefs());
  }

  private static void opsBracket() throws Exception {
    Fiber f = fiber();
    pushStop(f);
    Object payload = new Object();
    String value =
        AnnotateStackOps.withAnnotation(f, payload, () -> {
          if (f.topInfo() != AnnotateStackFrame.frame()) {
            throw new IllegalStateException("frame missing inside body");
          }
          return "body-value";
        });
    check("bracket returns body value", "body-value".equals(value), value);
    check("bracket pops", f.stackDepthRefs() == 1, f.stackDepthRefs());
    RuntimeException bomb = new RuntimeException("bomb");
    try {
      AnnotateStackOps.withAnnotation(f, payload, () -> {
        throw bomb;
      });
      check("bracket rethrows", false, "swallowed");
    } catch (RuntimeException caught) {
      check("bracket rethrows", caught == bomb, caught);
    }
    check("throwing body still pops", f.stackDepthRefs() == 1, f.stackDepthRefs());
    check("ops push", AnnotateStackOps.push(f, payload), f.faultMessage());
    check("ops pop returns payload", AnnotateStackOps.pop(f) == payload, "payload");
    check("ops site push", AnnotateStackOps.push(f, payload, 1, 2), f.faultMessage());
    check("site pop returns payload", AnnotateStackOps.pop(f) == payload, "payload");
    String siteValue = AnnotateStackOps.withAnnotation(f, payload, 1, 2, () -> {
      if (!AnnotateStackFrame.isFrame(f.topInfo())) {
        throw new IllegalStateException("site frame missing inside body");
      }
      return "site-value";
    });
    check("site bracket returns body value", "site-value".equals(siteValue), siteValue);
    check("site bracket pops", f.stackDepthRefs() == 1, f.stackDepthRefs());
    try {
      AnnotateStackOps.pop(f);
      check("pop on stop refused", false, "accepted");
    } catch (IllegalStateException expected) {
      check("pop on stop refused",
          expected.getMessage().contains("without an annotation frame"), expected.getMessage());
    }
    check("refused pop keeps stop", f.stackDepthRefs() == 1, f.stackDepthRefs());
    Fiber tiny = new Fiber(Abi.DEFAULT_FUEL, 1, false);
    pushStop(tiny);
    try {
      AnnotateStackOps.withAnnotation(tiny, payload, () -> "unreached");
      check("bracket on full stack refused", false, "accepted");
    } catch (IllegalStateException expected) {
      check("bracket on full stack refused",
          expected.getMessage().contains("push failed"), expected.getMessage());
    }
  }

  private static void asyncSuspensionShape() {
    Fiber f = fiber();
    pushStop(f);
    Object payload = new Object();
    check("push installs frame",
        AnnotateStackFrame.push(f, payload), f.faultMessage());
    // AsyncUnwind suspends unknown transparent frames through this same
    // package-private packaging; the payload must travel in the snap.
    ApStack.FrameSnap snap = f.snapAndPop(AnnotateStackFrame.frame());
    check("snap keeps info", snap.info == AnnotateStackFrame.frame(), snap.info);
    check("snap carries payload",
        snap.refs.length == 1 && snap.refs[0] == payload, snap.refs.length);
    check("snap has no words", snap.words.length == 0, snap.words.length);
    check("depth refs back to stop", f.stackDepthRefs() == 1, f.stackDepthRefs());
    Object sitePayload = new Object();
    check("site push installs frame",
        AnnotateStackFrame.push(f, sitePayload, 2, 1), f.faultMessage());
    Info site = f.topInfo();
    ApStack.FrameSnap siteSnap = f.snapAndPop(site);
    check("site snap keeps geometry",
        siteSnap.info == site && siteSnap.info.wordArgs == 2 && siteSnap.info.refArgs == 1,
        siteSnap.info);
    check("site snap carries payload",
        siteSnap.refs.length == 1 && siteSnap.refs[0] == sitePayload, siteSnap.refs.length);
    check("site snap has no words", siteSnap.words.length == 0, siteSnap.words.length);
    check("site depth back to stop", f.stackDepthRefs() == 1, f.stackDepthRefs());
  }

  private static void existingReadersReportFrame() throws Exception {
    // GHC 9.14 decodes annotation frames through its dedicated ANN_FRAME
    // arm (type 65, AnnFrame{annotation}), never a bitmap return: every
    // per-site descriptor maps to ANN_FRAME by exact frame identity.
    int tag =
        StackDecodeItbl.nativeTypeFor(AnnotateStackFrame.frame(), 0, 1);
    check("decode maps to ANN_FRAME", tag == StackDecodeItbl.TAG_ANN_FRAME && tag == 65, tag);
    int siteTag =
        StackDecodeItbl.nativeTypeFor(AnnotateStackFrame.frameFor(2, 2), 0, 1);
    check("decode maps every site to ANN_FRAME", siteTag == StackDecodeItbl.TAG_ANN_FRAME, siteTag);

    // Follow GHC.Internal.Stack.Decode through the snapshot facade,
    // including the offset of the payload after the info word.
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    Object annotation = new Object();
    check("annotation push", AnnotateStackFrame.push(fiber, annotation), fiber);
    StackClone.Snapshot snap = StackClone.snapshot(fiber);
    Fiber result = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    StackDecodeFacade.getInfoTableAddrs(result, snap, 0L);
    check("snapshot ANN_FRAME", result.r[0] instanceof Addr table
        && table.readInt32OffAt(8) == 65, result.r[0]);
    check("offsetStgAnnFrameAnn", StackDecodeFacade.getStackClosure(snap, 1L) == annotation,
        annotation);
    try {
      StackDecodeFacade.getStackClosure(snap, 0L);
      throw new AssertionError("info word read as a closure");
    } catch (StackClone.CloneFailedException expected) {
      check("header refusal", expected.getMessage() != null, expected);
    }
    try {
      StackDecodeItbl.nativeTypeFor(null, 0, 0);
      throw new AssertionError("null info has a native type");
    } catch (StackClone.CloneFailedException expected) {
      check("null info refusal", expected.getMessage() != null, expected);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: AnnotateStackCheck");
    }
    frameContract();
    perSiteGeometry();
    pushReserveFailure();
    visibleDuringInnerAction();
    dispatcherMixedPassthrough();
    dispatcherStaleUpperLane();
    dispatcherVoidRejectsLive();
    poppedOnException();
    nestingOrder();
    opsBracket();
    asyncSuspensionShape();
    existingReadersReportFrame();
    System.out.println("AnnotateStackCheck: " + passed + " checks passed");
  }
}
