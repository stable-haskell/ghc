// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Exercises current-segment reserve against real spill and overflow paths. */
public final class FrameStableReserveCheck {
  private FrameStableReserveCheck() {}

  private static int checks;

  private static final Code CODE = new Code() {
    @Override public int run(int label, Fiber fiber) {
      fiber.popR();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      throw new UnsupportedOperationException();
    }
  };

  private record FullStack(Fiber fiber, Info oldInfo, Info pad,
      Info savedResume, Object savedRef) {}

  public static void main(String[] args) throws Exception {
    stableGrowKeepsResumeFrame();
    stableLimitFailureKeepsResumeFrame();
    ordinaryReserveStillSpillsAndRestores();
    System.out.println("FrameStableReserveCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean condition) {
    checks++;
    if (!condition) throw new AssertionError(name);
    System.out.println("PASS " + name);
  }

  private static Info info(String name, int kind, int refArgs, int refSlots) {
    return Info.block(CODE, 0, kind, name, 0, refArgs, 0, refSlots);
  }

  private static FullStack fullStack(int stackLimit) {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, stackLimit, true);
    Info oldInfo = info("old-frame", Abi.RETURN_POINT, 0, 0);
    Info pad = info("pad-frame", Abi.RETURN_POINT, 0, 0);
    Info savedResume = info("saved-ref-resume", Abi.RETURN_POINT, 1, 1);
    Object savedRef = new Object();
    // Reserve-then-push like production code: raw pushes are only valid
    // within already-reserved space, and the initial banks no longer span
    // the whole quantum. The filled 1024-deep segment is unchanged.
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("setup reserve old-frame: " + fiber.faultMessage());
    }
    fiber.pushInfo(oldInfo);
    for (int i = 0; i < Abi.INITIAL_STACK - 3; i++) {
      if (!fiber.reserve(0, 1)) {
        throw new AssertionError("setup reserve pad " + i + ": " + fiber.faultMessage());
      }
      fiber.pushInfo(pad);
    }
    if (!fiber.reserve(0, 2)) {
      throw new AssertionError("setup reserve saved: " + fiber.faultMessage());
    }
    fiber.pushR(savedRef);
    fiber.pushInfo(savedResume);
    fiber.r[0] = savedRef;
    fiber.next = savedResume;
    if (fiber.stackDepthRefs() != Abi.INITIAL_STACK) {
      throw new AssertionError("setup did not fill the initial reference segment");
    }
    return new FullStack(fiber, oldInfo, pad, savedResume, savedRef);
  }

  private static RootSnapshot.FiberRoots roots(Fiber fiber)
      throws RootSnapshot.SnapshotFailedException {
    return new RootSnapshot.Builder().addFiber(fiber).build().fibers().get(0);
  }

  private static boolean sameRoots(
      RootSnapshot.FiberRoots before, RootSnapshot.FiberRoots after) {
    if (before.totalLiveRefs != after.totalLiveRefs
        || before.liveRefArgs != after.liveRefArgs
        || !sameRefs(before.rRegs, after.rRegs)
        || before.refSegments.size() != after.refSegments.size()) return false;
    for (int i = 0; i < before.refSegments.size(); i++) {
      if (!sameRefs(before.refSegments.get(i), after.refSegments.get(i))) return false;
    }
    return true;
  }

  private static boolean sameRefs(Object[] left, Object[] right) {
    if (left.length != right.length) return false;
    for (int i = 0; i < left.length; i++) {
      if (left[i] != right[i]) return false;
    }
    return true;
  }

  private static void stableGrowKeepsResumeFrame() throws Exception {
    FullStack full = fullStack(Abi.INITIAL_STACK * 4);
    Fiber fiber = full.fiber();
    RootSnapshot.FiberRoots beforeRoots = roots(fiber);
    Fiber.StackView before = fiber.exportForClone();
    long beforeAllocated = fiber.allocatedStackBytes();
    long beforeFrames = fiber.framesPushed;
    check("stable reserve grows the full current segment",
        fiber.reserveCurrentSegment(0, 1));
    Fiber.StackView after = fiber.exportForClone();
    RootSnapshot.FiberRoots afterRoots = roots(fiber);
    check("stable reserve leaves old Info and saved REF in place",
        fiber.topInfo() == full.savedResume()
            && after.rs[after.rsp - 1] == full.savedResume()
            && after.rs[after.rsp - 2] == full.savedRef()
            && after.rs[0] == full.oldInfo());
    check("stable reserve preserves typed roots",
        sameRoots(beforeRoots, afterRoots));
    check("stable reserve grows only the current reference lane",
        after.ws == before.ws && after.rs != before.rs
            && after.rs.length == 2 * Abi.INITIAL_STACK
            && after.rsp == before.rsp
            && after.committedW == before.committedW
            && after.committedR == before.committedR);
    check("stable reserve accounts exactly for grown slots",
        fiber.allocatedStackBytes()
            == beforeAllocated + (long) Abi.INITIAL_STACK * Long.BYTES);
    check("stable reserve does not install an underflow frame",
        fiber.framesPushed == beforeFrames
            && fiber.stackDepthRefs() == Abi.INITIAL_STACK
            && fiber.topInfo() != UnderflowFrame.frame());

    check("resume Info pops from the unchanged frame",
        fiber.popR() == full.savedResume());
    check("saved REF payload pops from the unchanged frame",
        fiber.popR() == full.savedRef());
    fiber.r[0] = full.savedRef();
    Info next = info("next-case", Abi.RETURN_POINT, 1, 0);
    fiber.next = next;
    fiber.pushInfo(next);
    check("next frame fits in the grown current segment", fiber.topInfo() == next);
    check("next frame pops to the prior live frame",
        next.code.run(0, fiber) == Abi.RETURN && fiber.topInfo() == full.pad());
  }

  private static void stableLimitFailureKeepsResumeFrame() throws Exception {
    FullStack full = fullStack(Abi.INITIAL_STACK);
    Fiber fiber = full.fiber();
    RootSnapshot.FiberRoots beforeRoots = roots(fiber);
    Fiber.StackView before = fiber.exportForClone();
    long beforeAllocated = fiber.allocatedStackBytes();
    long beforeFrames = fiber.framesPushed;
    check("stable reserve at logical cap fails", !fiber.reserveCurrentSegment(0, 1));
    Fiber.StackView after = fiber.exportForClone();
    RootSnapshot.FiberRoots afterRoots = roots(fiber);
    check("failed stable reserve leaves old frame and saved REF untouched",
        after.rs == before.rs && after.ws == before.ws
            && after.rsp == before.rsp && after.wsp == before.wsp
            && after.committedR == before.committedR
            && after.committedW == before.committedW
            && fiber.topInfo() == full.savedResume()
            && after.rs[after.rsp - 2] == full.savedRef()
            && after.rs[0] == full.oldInfo());
    check("failed stable reserve preserves typed roots",
        sameRoots(beforeRoots, afterRoots));
    check("failed stable reserve preserves allocation and frame counts",
        fiber.allocatedStackBytes() == beforeAllocated
            && fiber.framesPushed == beforeFrames
            && fiber.stackDepthRefs() == Abi.INITIAL_STACK);
    check("failed stable reserve raises stack overflow",
        fiber.raised != null && HsException.STACK_OVERFLOW.equals(fiber.raised.tag())
            && fiber.faultMessage() != null
            && fiber.faultMessage().contains("stack limit exceeded")
            && fiber.reserveFailed() == Abi.RAISE);
  }

  private static void ordinaryReserveStillSpillsAndRestores() {
    FullStack full = fullStack(Abi.INITIAL_STACK * 4);
    Fiber fiber = full.fiber();
    Fiber.StackView before = fiber.exportForClone();
    long beforeAllocated = fiber.allocatedStackBytes();
    long beforeFrames = fiber.framesPushed;
    check("ordinary reserve retains spill behavior", fiber.reserve(0, 1));
    Fiber.StackView spilled = fiber.exportForClone();
    check("ordinary reserve installs the underflow link",
        fiber.topInfo() == UnderflowFrame.frame()
            && spilled.rs[0] instanceof Fiber.SavedSegment
            && spilled.rs[1] == UnderflowFrame.frame()
            && fiber.framesPushed == beforeFrames + 1
            && fiber.stackDepthRefs() == Abi.INITIAL_STACK + 2);
    check("ordinary spill accounts both fresh lanes",
        fiber.allocatedStackBytes()
            == beforeAllocated + 2L * Abi.INITIAL_STACK * Long.BYTES);
    Info next = info("spilled-next", Abi.RETURN_POINT, 0, 0);
    fiber.pushInfo(next);
    fiber.next = UnderflowFrame.frame();
    check("next frame executes before underflow restore",
        next.code.run(0, fiber) == Abi.RETURN);
    check("underflow restores the prior resume and saved REF",
        UnderflowFrame.frame().code.run(0, fiber) == Abi.RETURN
            && fiber.topInfo() == full.savedResume()
            && fiber.exportForClone().rs[fiber.exportForClone().rsp - 2] == full.savedRef());
    Fiber.StackView restored = fiber.exportForClone();
    check("ordinary restore returns committed counts and allocation",
        restored.committedW == before.committedW
            && restored.committedR == before.committedR
            && restored.rs.length == before.rs.length
            && fiber.stackDepthRefs() == Abi.INITIAL_STACK
            && fiber.allocatedStackBytes() == beforeAllocated);
  }
}
