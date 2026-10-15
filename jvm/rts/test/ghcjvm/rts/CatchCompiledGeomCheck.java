// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Compiled catch frame geometry: the direct 1W1REF layout is unchanged, the
 * compiled layout is a DISTINCT 1W2REF label, {@link CatchFrame#isFrame}
 * resolves both exactly, {@code info(label)} resolves both exactly, and a
 * failed {@link CatchFrame#pushCompiled} reservation leaves no partial frame.
 */
public final class CatchCompiledGeomCheck {
  private CatchCompiledGeomCheck() {}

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

  private static void directUnchanged() {
    Info direct = CatchFrame.frame();
    check("direct kind", direct.kind == Abi.RETURN_POINT);
    check("direct 1W1REF", direct.wordSlots == 1 && direct.refSlots == 1);
    check("direct label", "<catch>".equals(direct.name));
    Info handler = Info.block(new StopProbe(), 0, Abi.FUNCTION, "geom-direct-h", 0, 1, 0, 0);
    Fiber f = new Fiber(10_000, 128, true);
    f.pushInfo(Stop.frame(0, 0));
    check("direct push", CatchFrame.push(f, handler, Abi.MASKED_INTERRUPTIBLE));
    check("direct depths",
        f.stackDepthWords() == 1 && f.stackDepthRefs() == 3);
    check("direct top", f.topInfo() == direct);
    Fiber.StackView view = f.exportForClone();
    check("direct words",
        view.wsp == 1 && view.ws[0] == Abi.MASKED_INTERRUPTIBLE);
    check("direct refs bottom-to-top",
        view.rsp == 3 && view.rs[1] == handler && view.rs[2] == direct);
  }

  /** Minimal FUNCTION owner for probe handler Infos. */
  private static final class StopProbe extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("probe ran");
    }

    @Override
    public Info info(int label) {
      throw new IllegalStateException("probe info");
    }
  }

  private static void compiledLayout() {
    Info direct = CatchFrame.frame();
    Info compiled = CatchFrame.compiledFrame();
    check("compiled distinct", compiled != direct);
    check("compiled label distinct",
        "<catch-compiled>".equals(compiled.name) && !compiled.name.equals(direct.name));
    check("compiled kind", compiled.kind == Abi.RETURN_POINT);
    check("compiled 1W2REF", compiled.wordSlots == 1 && compiled.refSlots == 2);
    Info trampoline = Info.block(new StopProbe(), 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    Object closure = new Box(11);
    Fiber f = new Fiber(10_000, 128, true);
    f.pushInfo(Stop.frame(0, 0));
    check("compiled push",
        CatchFrame.pushCompiled(f, trampoline, closure, Abi.MASKED_UNINTERRUPTIBLE));
    check("compiled depths",
        f.stackDepthWords() == 1 && f.stackDepthRefs() == 4);
    check("compiled top", f.topInfo() == compiled);
    Fiber.StackView view = f.exportForClone();
    check("compiled word is the saved mask",
        view.wsp == 1 && view.ws[0] == Abi.MASKED_UNINTERRUPTIBLE);
    check("compiled refs bottom-to-top handlerClosure,trampoline,info",
        view.rsp == 4 && view.rs[1] == closure && view.rs[2] == trampoline
            && view.rs[3] == compiled);
    // Manual pop order mirrors the integrator pop body.
    check("pop compiled info", f.popR() == compiled);
    check("pop trampoline", f.popR() == trampoline);
    check("pop closure", f.popR() == closure);
    check("pop saved word", f.popW() == Abi.MASKED_UNINTERRUPTIBLE);
    check("popped back to stop",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 1);
  }

  private static void identities() {
    Info direct = CatchFrame.frame();
    Info compiled = CatchFrame.compiledFrame();
    check("isFrame direct", CatchFrame.isFrame(direct));
    check("isFrame compiled", CatchFrame.isFrame(compiled));
    check("isFrame rejects mask", !CatchFrame.isFrame(MaskFrame.frame()));
    check("isFrame rejects stop", !CatchFrame.isFrame(Stop.frame(0, 0)));
    check("isFrame rejects void", !CatchFrame.isFrame(ApplyFrame.voidFrame()));
    Info fun = Info.block(new StopProbe(), 0, Abi.FUNCTION, "geom-fun", 0, 1, 0, 0);
    check("isFrame rejects function", !CatchFrame.isFrame(fun));
    check("isFrame rejects null", !CatchFrame.isFrame(null));
    check("info resolves direct", direct.code.info(0) == direct);
    check("info resolves compiled", compiled.code.info(0) == compiled);
  }

  private static void atomicReserve() {
    Info trampoline = Info.block(new StopProbe(), 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
    Object closure = new Box(12);
    Fiber f = new Fiber(10_000, 3, true);
    f.pushInfo(Stop.frame(0, 0));
    check("compiled push fails past the limit",
        !CatchFrame.pushCompiled(f, trampoline, closure, Abi.UNMASKED));
    check("failed push leaves no partial frame",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 1 && f.topInfo().kind == Abi.STOP);
    check("failed push raises stack overflow",
        f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()));
    // The smaller direct shape still fits the same fiber: nothing partial
    // was left behind by the failed compiled push.
    Info handler = Info.block(new StopProbe(), 0, Abi.FUNCTION, "geom-h", 0, 1, 0, 0);
    check("direct push fits after failed compiled push",
        CatchFrame.push(f, handler, Abi.UNMASKED));
    check("direct push depths",
        f.stackDepthWords() == 1 && f.stackDepthRefs() == 3 && f.topInfo() == CatchFrame.frame());
  }

  public static void main(String[] args) {
    directUnchanged();
    compiledLayout();
    identities();
    atomicReserve();
    System.out.println("catch-compiled-geom " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
