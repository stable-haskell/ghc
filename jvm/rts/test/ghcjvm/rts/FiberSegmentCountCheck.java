// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Focused checks for Fiber's non-mutating attached-segment count. */
public final class FiberSegmentCountCheck {
  private static int checks;
  private static int failures;

  private FiberSegmentCountCheck() {}

  public static void main(String[] args) {
    Fiber empty = new Fiber(1000, 1 << 20, false);
    checkCount("empty stack has one segment", empty, 1);

    Fiber single = new Fiber(1000, 1 << 20, false);
    single.pushInfo(Stop.frame(0, 0));
    check("single ordinary frame fits", ProfileFrame.push(single, "single"));
    checkCount("single segment with frames", single, 1);

    Fiber reserveThenPush = new Fiber(1 << 20, 1 << 20, false);
    reserveThenPush.pushInfo(Stop.frame(0, 0));
    check(
        "reserve spills then caller pushes reference",
        reserveThenPushSpill(reserveThenPush));
    check(
        "profile pushes above reserve witness",
        ProfileFrame.push(reserveThenPush, "after-spill"));
    checkCount("base link counts below pushed slots and frame", reserveThenPush, 2);

    Fiber linked = new Fiber(1 << 20, 1 << 20, false);
    linked.pushInfo(Stop.frame(0, 0));
    check("first profile reserve spills", spillWithProfiles(linked));
    checkCount("base link still counts below pushed profile", linked, 2);

    check("second reserve spills", spillWithProfiles(linked));
    checkCount("two saved links count through top profile", linked, 3);

    popProfilesToLink(linked);
    check("restore top segment", runUnderflow(linked));
    checkCount("one link remains after restore", linked, 2);

    popProfilesToLink(linked);
    check("restore middle segment", runUnderflow(linked));
    checkCount("restored bottom is one segment", linked, 1);

    checkWordLaneSpill("word spill from zero reference slots", false, 0);
    checkWordLaneSpill("word spill from stop-only reference extent", true, 1);

    System.out.println("FiberSegmentCountCheck: " + checks + " checks, " + failures + " failures");
    if (failures != 0) {
      System.exit(1);
    }
  }

  /** Push complete PROFILE frames until reserve creates another segment. */
  private static boolean spillWithProfiles(Fiber fiber) {
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      long before = fiber.framesPushed;
      if (!ProfileFrame.push(fiber, "pad")) {
        return false;
      }
      long pushed = fiber.framesPushed - before;
      if (pushed == 2) {
        return true; // spill link plus the requested PROFILE frame
      }
      if (pushed != 1) {
        return false;
      }
    }
    return false;
  }

  /** Preserve the original reserve-then-push diagnostic witness. */
  private static boolean reserveThenPushSpill(Fiber fiber) {
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      long before = fiber.framesPushed;
      if (!fiber.reserve(0, 1)) {
        return false;
      }
      if (fiber.framesPushed != before) {
        fiber.pushR("after-spill");
        return true;
      }
      fiber.pushR("pad");
    }
    return false;
  }

  /** Exercise spills caused by the word lane with short saved reference extents. */
  private static void checkWordLaneSpill(String name, boolean withStop, int savedRefs) {
    Fiber fiber = new Fiber(1 << 20, 1 << 20, false);
    if (withStop) {
      fiber.pushInfo(Stop.frame(0, 0));
    }
    // Reserve-then-push like production code: raw pushes are only valid
    // within already-reserved space, and the initial banks no longer span
    // the whole quantum. The 1024-deep fill and the spill it triggers are
    // unchanged.
    for (int i = 0; i < Abi.INITIAL_STACK; i++) {
      if (!fiber.reserve(1, 0)) {
        check(name + " fill reserve", false);
        return;
      }
      fiber.pushW(i);
    }

    long framesBefore = fiber.framesPushed;
    boolean reserved = fiber.reserve(1, 0);
    Fiber.StackView link = fiber.exportForClone();
    Fiber.SavedSegment prev =
        link.rsp >= 2 && link.rs[0] instanceof Fiber.SavedSegment segment ? segment : null;
    check(
        name + " spills and preserves saved ref extent",
        reserved
            && fiber.framesPushed == framesBefore + 1
            && prev != null
            && prev.rsp == savedRefs);
    if (!reserved || prev == null) {
      return;
    }

    fiber.pushW(0x51L);
    check(name + " pushes PROFILE above new link", ProfileFrame.push(fiber, "word-spill"));
    checkCount(name + " counts short-ref saved segment", fiber, 2);
    popProfilesToLink(fiber);
    check(name + " restores saved segment", runUnderflow(fiber));
    checkCount(name + " restored short-ref segment is one", fiber, 1);
  }

  private static void popProfilesToLink(Fiber fiber) {
    Fiber.StackView view = fiber.exportForClone();
    while (view.rsp > 2) {
      if (fiber.topInfo() != ProfileFrame.frame()
          || ProfileFrame.frame().code.run(0, fiber) != Abi.RETURN) {
        check("profile frames pop to canonical link", false);
        return;
      }
      view = fiber.exportForClone();
    }
    check(
        "profile frames pop to canonical link",
        view.rsp == 2 && view.rs[1] == UnderflowFrame.frame());
  }

  private static boolean runUnderflow(Fiber fiber) {
    return fiber.topInfo() == UnderflowFrame.frame()
        && UnderflowFrame.frame().code.run(0, fiber) == Abi.RETURN;
  }

  private static void checkCount(String name, Fiber fiber, int expected) {
    Fiber.StackView before = fiber.exportForClone();
    long framesBefore = fiber.framesPushed;
    int count = fiber.segmentCount();
    Fiber.StackView after = fiber.exportForClone();
    check(name, count == expected);
    check(
        name + " does not mutate stack",
        before.ws == after.ws
            && before.rs == after.rs
            && before.wsp == after.wsp
            && before.rsp == after.rsp
            && before.committedW == after.committedW
            && before.committedR == after.committedR
            && framesBefore == fiber.framesPushed);
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + name);
    } else {
      System.out.println("ok " + name);
    }
  }
}
