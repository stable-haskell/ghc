// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Compiled catch capture: a {@link ContinuationCapture} over a compiled
 * 1W2REF frame preserves the unique handler-closure identity, the trampoline
 * identity, and the saved word verbatim; the saved word is never rebased as
 * a mask restore. One capture serves repeated normal and throwing resumes,
 * with VOID and mixed result shapes completing balanced.
 */
public final class CatchCompiledCaptureCheck {
  private CatchCompiledCaptureCheck() {}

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

  private static Fiber fiber(int limit) {
    return new Fiber(10_000, limit, true);
  }

  private static void prompt(Fiber f, PromptTag tag) {
    if (!f.reserve(0, 2)) {
      throw new AssertionError("prompt reserve failed: " + f.faultMessage());
    }
    f.pushR(tag);
    f.pushInfo(PromptFrame.frame());
  }

  /** Returns {@code result} in {@code r[0]} with no stack effect. */
  private static final class ValueBlock extends Code {
    final Object result;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "ccc-value", 0, 0, 0, 0);

    ValueBlock(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Raises {@code ex} with no stack effect. */
  private static final class RaiseBlock extends Code {
    final HsException ex;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "ccc-raise", 0, 0, 0, 0);

    RaiseBlock(HsException ex) {
      this.ex = ex;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Raise-only pop above a captured compiled frame: unwinds, never runs. */
  private static final class PopRaiseOnly extends Code {
    static final PopRaiseOnly CODE = new PopRaiseOnly();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("raise-only pop ran");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /**
   * Runnable pop for the compiled layout with a VOID result contract: pops
   * pop info, compiled info, trampoline, closure, then the saved word, and
   * returns with no result registers.
   */
  private static final class PopVoid extends Code {
    static final PopVoid CODE = new PopVoid();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // pop-catch Info
      f.popR(); // compiledCatchInfo
      f.popR(); // trampoline
      f.popR(); // handlerClosure
      f.popW(); // savedMask
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /**
   * Runnable pop for the compiled layout declaring one incoming reference
   * lane (the integrator {@code catchPopFrame(List)} declares the actual
   * incoming lanes): pops pop info, compiled info, trampoline, closure, then
   * the saved word, preserving the result registers.
   */
  private static final class PopRef1 extends Code {
    static final PopRef1 CODE = new PopRef1();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch-pop>", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // pop-catch Info
      f.popR(); // compiledCatchInfo
      f.popR(); // trampoline
      f.popR(); // handlerClosure
      f.popW(); // savedMask
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /**
   * Runnable pop for the compiled layout with a mixed result contract: pops
   * the compiled shape, then publishes one word plus one reference result.
   */
  private static final class PopMixed extends Code {
    final long wordResult;
    final Object refResult;
    final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "<catch-pop>", 1, 1, 0, 0);

    PopMixed(long wordResult, Object refResult) {
      this.wordResult = wordResult;
      this.refResult = refResult;
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // pop-catch Info
      f.popR(); // compiledCatchInfo
      f.popR(); // trampoline
      f.popR(); // handlerClosure
      f.popW(); // savedMask
      f.w[0] = wordResult;
      f.r[0] = refResult;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return frame;
    }
  }

  /**
   * 0W2R trampoline stand-in: reads {@code r[1]}/{@code r[0]}, takes
   * {@code r[1]} (consumer-cleared handoff scratch, as production must),
   * returns.
   */
  private static final class Trampoline extends Code {
    final Object expected;
    final Object payload;
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    int calls;
    int entryMask = -1;
    boolean sawClosure;
    boolean sawPayload;

    Trampoline(Object expected, Object payload) {
      this.expected = expected;
      this.payload = payload;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      sawClosure = f.r[1] == expected;
      sawPayload = f.r[0] == payload;
      entryMask = f.mask;
      if (!sawClosure || !sawPayload) {
        return f.fault("trampoline handoff mismatch r0=" + f.r[0] + " r1=" + f.r[1]);
      }
      f.r[1] = null; // take the handoff register: consumer-cleared scratch.
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static ContinuationCapture capture(Fiber f, PromptTag tag) {
    try {
      ContinuationCapture cap = ContinuationCapture.prepare(f, tag);
      cap.detach(f);
      return cap;
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError("capture rejected: " + rejected.getMessage(), rejected);
    }
  }

  private static void identityRoundTrip() {
    PromptTag tag = PromptTag.fresh();
    Object closure = new Box(11);
    Object payload = new Box(12);
    Trampoline trampoline = new Trampoline(closure, payload);
    int saved = Abi.MASKED_INTERRUPTIBLE;
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 1));
    prompt(f, tag);
    if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, saved)) {
      throw new AssertionError("capture push failed: " + f.faultMessage());
    }
    if (!f.reserve(0, 1)) {
      throw new AssertionError("capture pop reserve failed: " + f.faultMessage());
    }
    f.pushInfo(PopRaiseOnly.FRAME);
    ContinuationCapture cap = capture(f, tag);
    check("capture holds pop plus compiled catch", cap.frameCount() == 2);
    check("capture word extent", cap.wordSlots() == 1);
    check("capture ref extent", cap.refSlots() == 4);
    check("captured catch never adjusts the mask", !cap.adjustsMask());
    check("detach leaves the prompt owner at stop",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 1 && f.topInfo().kind == Abi.STOP);
    // Restore onto a fresh fiber and verify the exact payload identities.
    Fiber g = fiber(128);
    g.pushInfo(Stop.frame(0, 1));
    check("restore installs", cap.restore(g) == Abi.CONTINUE);
    Fiber.StackView view = g.exportForClone();
    check("restored word is the saved mask", view.wsp == 1 && view.ws[0] == saved);
    check("restored refs keep closure/trampoline/info identities",
        view.rsp == 5 && view.rs[1] == closure && view.rs[2] == trampoline.entry
            && view.rs[3] == CatchFrame.compiledFrame() && view.rs[4] == PopRaiseOnly.FRAME);
    // The restored frame delivers to the unique restored closure.
    int context = Abi.UNMASKED;
    g.mask = context;
    g.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
    int status = Dispatcher.run(g);
    check("restored catch completes", status == Abi.DONE);
    check("restored catch delivers to the unique closure",
        trampoline.calls == 1 && trampoline.sawClosure && trampoline.sawPayload);
    check("restored handler entry masked",
        trampoline.entryMask == Abi.MASKED_INTERRUPTIBLE);
    check("restored catch restores the mask", g.mask == context);
    check("restored catch leaves the stack empty",
        g.stackDepthWords() == 0 && g.stackDepthRefs() == 0);
  }

  private static void voidResult() {
    PromptTag tag = PromptTag.fresh();
    Object closure = new Box(21);
    Trampoline trampoline = new Trampoline(closure, null);
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 0));
    prompt(f, tag);
    if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, Abi.UNMASKED)) {
      throw new AssertionError("void push failed: " + f.faultMessage());
    }
    if (!f.reserve(0, 1)) {
      throw new AssertionError("void pop reserve failed: " + f.faultMessage());
    }
    f.pushInfo(PopVoid.FRAME);
    ContinuationCapture cap = capture(f, tag);
    Fiber g = fiber(128);
    g.pushInfo(Stop.frame(0, 0));
    check("void restore installs", cap.restore(g) == Abi.CONTINUE);
    g.next = new ValueBlock(null).entry;
    int status = Dispatcher.run(g);
    check("void resume completes", status == Abi.DONE);
    check("void resume leaves the stack empty",
        g.stackDepthWords() == 0 && g.stackDepthRefs() == 0);
  }

  private static void mixedResult() {
    PromptTag tag = PromptTag.fresh();
    Object closure = new Box(31);
    Object refResult = new Box(32);
    long wordResult = 0x5EED_1234L;
    Trampoline trampoline = new Trampoline(closure, null);
    PopMixed pop = new PopMixed(wordResult, refResult);
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(1, 1));
    prompt(f, tag);
    if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, Abi.UNMASKED)) {
      throw new AssertionError("mixed push failed: " + f.faultMessage());
    }
    if (!f.reserve(0, 1)) {
      throw new AssertionError("mixed pop reserve failed: " + f.faultMessage());
    }
    f.pushInfo(pop.frame);
    ContinuationCapture cap = capture(f, tag);
    Fiber g = fiber(128);
    g.pushInfo(Stop.frame(1, 1));
    check("mixed restore installs", cap.restore(g) == Abi.CONTINUE);
    g.next = new ValueBlock(null).entry;
    int status = Dispatcher.run(g);
    check("mixed resume completes", status == Abi.DONE);
    check("mixed resume delivers the ref result", g.r[0] == refResult);
    check("mixed resume delivers the word result", g.w[0] == wordResult);
    check("mixed resume leaves the stack empty",
        g.stackDepthWords() == 0 && g.stackDepthRefs() == 0);
  }

  private static void repeatedResumes() {
    // One capture serves a normal resume and a throwing resume.
    PromptTag tag = PromptTag.fresh();
    Object closure = new Box(41);
    Object payload = new Box(42);
    Object normal = new Box(43);
    Trampoline trampoline = new Trampoline(closure, payload);
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 1));
    prompt(f, tag);
    if (!CatchFrame.pushCompiled(f, trampoline.entry, closure, Abi.UNMASKED)) {
      throw new AssertionError("repeated push failed: " + f.faultMessage());
    }
    if (!f.reserve(0, 1)) {
      throw new AssertionError("repeated pop reserve failed: " + f.faultMessage());
    }
    // Runnable pop declaring the incoming lane: normal resumes complete
    // through it, throwing resumes unwind past it to the compiled catch.
    f.pushInfo(PopRef1.FRAME);
    ContinuationCapture cap = capture(f, tag);
    Fiber normalFiber = fiber(128);
    normalFiber.pushInfo(Stop.frame(0, 1));
    check("normal restore installs", cap.restore(normalFiber) == Abi.CONTINUE);
    normalFiber.next = new ValueBlock(normal).entry;
    check("normal resume completes", Dispatcher.run(normalFiber) == Abi.DONE);
    check("normal resume delivers", normalFiber.r[0] == normal);
    check("normal resume leaves the stack empty",
        normalFiber.stackDepthWords() == 0 && normalFiber.stackDepthRefs() == 0);
    Fiber throwingFiber = fiber(128);
    throwingFiber.pushInfo(Stop.frame(0, 1));
    check("throwing restore installs", cap.restore(throwingFiber) == Abi.CONTINUE);
    throwingFiber.next = new RaiseBlock(new HsException(HsException.USER, payload)).entry;
    check("throwing resume completes", Dispatcher.run(throwingFiber) == Abi.DONE);
    check("throwing resume delivers to the unique closure",
        trampoline.calls == 1 && trampoline.sawClosure && trampoline.sawPayload);
    check("throwing resume leaves the stack empty",
        throwingFiber.stackDepthWords() == 0 && throwingFiber.stackDepthRefs() == 0);
  }

  private static void rejectsMalformed() {
    // A compiled frame with a corrupt saved word is rejected, and the live
    // stack is untouched.
    PromptTag tag = PromptTag.fresh();
    Object closure = new Box(51);
    Info trampoline =
        Info.block(new PopVoid(), 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    Fiber f = fiber(128);
    f.pushInfo(Stop.frame(0, 0));
    prompt(f, tag);
    if (!f.reserve(1, 3)) {
      throw new AssertionError("malformed reserve failed: " + f.faultMessage());
    }
    f.pushW(99); // not a mask
    f.pushR(closure);
    f.pushR(trampoline);
    f.pushInfo(CatchFrame.compiledFrame());
    int wordsBefore = f.stackDepthWords();
    int refsBefore = f.stackDepthRefs();
    boolean rejected = false;
    try {
      ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected expected) {
      rejected = true;
    }
    check("corrupt saved word rejects", rejected);
    check("rejected capture leaves the live stack alone",
        f.stackDepthWords() == wordsBefore && f.stackDepthRefs() == refsBefore);
    // A direct frame with a non-Info handler is rejected too.
    PromptTag tag2 = PromptTag.fresh();
    Fiber g = fiber(128);
    g.pushInfo(Stop.frame(0, 0));
    prompt(g, tag2);
    if (!g.reserve(1, 2)) {
      throw new AssertionError("malformed direct reserve failed: " + g.faultMessage());
    }
    g.pushW(Abi.UNMASKED);
    g.pushR(new Box(52)); // not an Info
    g.pushInfo(CatchFrame.frame());
    boolean rejectedDirect = false;
    try {
      ContinuationCapture.prepare(g, tag2);
    } catch (ContinuationCapture.Rejected expected) {
      rejectedDirect = true;
    }
    check("non-Info direct handler rejects", rejectedDirect);
  }

  public static void main(String[] args) {
    identityRoundTrip();
    voidResult();
    mixedResult();
    repeatedResumes();
    rejectsMalformed();
    System.out.println("catch-compiled-capture " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
