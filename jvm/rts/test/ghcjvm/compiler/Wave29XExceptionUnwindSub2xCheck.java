// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.RaiseOps;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.Stop;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 29X focused check: zero-allocation {@code StackClone} snapshot fast
 * path, sync {@code raiseIO#} wrapper reuse, and snapshot fault contracts.
 *
 * <ul>
 *   <li>Differential: a single-segment stack snapshots through the fast path
 *   with frame names, live-slot totals, and lazy {@code framesBottomFirst} /
 *   {@code framesTopFirst} views identical to the contract the slow path
 *   enforces; the owner stack is unchanged.</li>
 *   <li>Allocation: re-raising the identical payload reuses the fiber-private
 *   {@code USER} wrapper (no per-reraise allocation on the
 *   {@code bracket_} rethrow path).</li>
 *   <li>Fault/corrupt-extent: non-{@code Info} tops, short frames, dangling
 *   word slots, slot-budget overflow, and negative budgets still fail at
 *   {@code snapshot()} time with the exact same {@code FailReason}.</li>
 * </ul>
 *
 * <p>Full catch-geometry unwind stays covered by
 * {@code R5CorrCatchHandoffCheck}; async {@code throwTo} delivery stays
 * covered by {@code AsyncCheck} / {@code Wave8ThrowToCheck} /
 * {@code Wave29ISchedulerTimerAndRaiseCheck}.
 */
public final class Wave29XExceptionUnwindSub2xCheck {
  private Wave29XExceptionUnwindSub2xCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    raiseReusesWrapperForIdenticalPayload();
    raiseNewPayloadInstallsNewWrapper();
    fastPathSnapshotMixedStack();
    emptySnapshot();
    faultNonInfoTop();
    faultShortFrame();
    faultDanglingWords();
    faultSlotBudget();
    faultNegativeBudget();
    catchUnwindPrepass();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave29x-exception-unwind-sub2x " + n + " failures");
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static void pushWordFrame(Fiber f, long word) {
    if (!f.reserve(1, 1)) {
      throw new AssertionError("reserve failed for <apply/w>");
    }
    f.pushW(word);
    f.pushInfo(ApplyFrame.word());
  }

  private static void pushRefFrame(Fiber f, Object ref) {
    if (!f.reserve(0, 2)) {
      throw new AssertionError("reserve failed for <apply/r>");
    }
    f.pushR(ref);
    f.pushInfo(ApplyFrame.ref());
  }

  // ------------------------------------------------------------ allocation

  private static void raiseReusesWrapperForIdenticalPayload() {
    Fiber f = fiber();
    Object payload = new Object();
    int first = RaiseOps.raise(f, payload);
    HsException before = f.raised;
    int second = RaiseOps.raise(f, payload);
    check("reraise status is RAISE", first == Abi.RAISE && second == Abi.RAISE,
        first + "/" + second);
    check("reraise reuses USER wrapper", f.raised == before,
        String.valueOf(f.raised));
    check("reraise keeps USER tag",
        f.raised != null && HsException.USER.equals(f.raised.tag()),
        f.raised == null ? "null" : f.raised.tag());
    check("reraise keeps payload identity",
        f.raised != null && f.raised.payload() == payload, "payload");
  }

  private static void raiseNewPayloadInstallsNewWrapper() {
    Fiber f = fiber();
    Object first = new Object();
    Object second = new Object();
    RaiseOps.raise(f, first);
    HsException before = f.raised;
    RaiseOps.raise(f, second);
    check("new payload installs new wrapper", f.raised != null && f.raised != before,
        String.valueOf(f.raised));
    check("new payload wins", f.raised != null && f.raised.payload() == second,
        "payload");
  }

  // ------------------------------------------------------------ differential

  private static void fastPathSnapshotMixedStack() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask reserve");
    }
    Object refPayload = new Object();
    pushWordFrame(f, 0x1111222233334444L);
    pushRefFrame(f, refPayload);
    String before = f.stackSummary();
    StackClone.Snapshot s;
    try {
      s = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("fast-path snapshot succeeds", false, e.reason() + ": " + e.getMessage());
      return;
    }
    check("fast-path snapshot succeeds", true, "");
    check("single segment", s.segmentCount() == 1, String.valueOf(s.segmentCount()));
    check("live word total", s.totalWords() == 2, String.valueOf(s.totalWords()));
    check("live ref total", s.totalRefs() == 5, String.valueOf(s.totalRefs()));
    List<String> bottom = frameNames(s.framesBottomFirst());
    List<String> top = frameNames(s.framesTopFirst());
    List<String> reversed = new ArrayList<>(bottom);
    java.util.Collections.reverse(reversed);
    check("bottom-first order",
        bottom.equals(List.of("<stop>", "<mask>", "<apply/w>", "<apply/r>")),
        String.valueOf(bottom));
    check("top-first is bottom-first reversed", top.equals(reversed), String.valueOf(top));
    check("lazy view is stable",
        frameNames(s.framesBottomFirst()).equals(bottom), "second read");
    check("owner unchanged by snapshot", before.equals(f.stackSummary()), "mutated");
    StackClone.Snapshot again;
    try {
      again = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("repeat snapshot succeeds", false, e.reason().toString());
      return;
    }
    check("repeat snapshot succeeds", true, "");
    check("repeat snapshot identical",
        frameNames(again.framesBottomFirst()).equals(bottom)
            && again.totalWords() == 2 && again.totalRefs() == 5,
        "diverged");
  }

  private static void emptySnapshot() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    StackClone.Snapshot s;
    try {
      s = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("stop-only snapshot succeeds", false, e.reason() + ": " + e.getMessage());
      return;
    }
    check("stop-only snapshot succeeds", true, "");
    check("stop-only totals zero", s.totalWords() == 0 && s.totalRefs() == 1,
        s.totalWords() + "w/" + s.totalRefs() + "r");
    check("stop-only one frame",
        frameNames(s.framesBottomFirst()).equals(List.of("<stop>")),
        String.valueOf(frameNames(s.framesBottomFirst())));
  }

  // ------------------------------------------------------------------ faults

  private static void expectFault(String name, Fiber f, int maxSlots,
      StackClone.FailReason want) {
    try {
      StackClone.snapshot(f, maxSlots);
      check(name, false, "no fault");
    } catch (StackClone.CloneFailedException e) {
      check(name, e.reason() == want, e.reason() + ": " + e.getMessage());
    }
  }

  private static void faultNonInfoTop() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    if (!f.reserve(0, 1)) {
      throw new AssertionError("reserve failed");
    }
    f.pushR(new Object());
    expectFault("non-Info top is CORRUPT_EXTENT", f, Integer.MAX_VALUE,
        StackClone.FailReason.CORRUPT_EXTENT);
  }

  private static void faultShortFrame() {
    Fiber f = fiber();
    if (!f.reserve(0, 1)) {
      throw new AssertionError("reserve failed");
    }
    // <apply/r> needs one ref slot but only its own Info sits on the stack.
    f.pushInfo(ApplyFrame.ref());
    expectFault("short frame is CORRUPT_EXTENT", f, Integer.MAX_VALUE,
        StackClone.FailReason.CORRUPT_EXTENT);
  }

  private static void faultDanglingWords() {
    Fiber f = fiber();
    if (!f.reserve(1, 0)) {
      throw new AssertionError("reserve failed");
    }
    f.pushW(7L);
    expectFault("dangling words are CORRUPT_EXTENT", f, Integer.MAX_VALUE,
        StackClone.FailReason.CORRUPT_EXTENT);
  }

  private static void faultSlotBudget() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    pushWordFrame(f, 1L);
    // Live slots are 1 word + 2 refs; a zero budget must refuse.
    expectFault("over-budget snapshot is ALLOC_FAILED", f, 0,
        StackClone.FailReason.ALLOC_FAILED);
  }

  private static void faultNegativeBudget() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    expectFault("negative budget is ALLOC_FAILED", f, -1,
        StackClone.FailReason.ALLOC_FAILED);
  }

  // ------------------------------------------------- sync unwind pre-pass

  /**
   * Nested-{@code bracket_} shape ({@code Stop}, {@code Mask}, {@code
   * Catch}, live {@code Apply}): the synchronous raise pre-pass must stop
   * with the handler on top ({@code Stop}, {@code Mask}, {@code Catch}),
   * return {@code RAISE} with the payload intact, and stay there on
   * re-raise — identically with or without the validated catch hint.
   */
  private static void catchUnwindPrepass() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask reserve");
    }
    if (!CatchFrame.push(f, CatchFrame.standardTrampoline(), Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("catch reserve");
    }
    pushWordFrame(f, 0xCA7CL);
    StackClone.Snapshot pre;
    try {
      pre = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("catch-stack snapshot succeeds", false, e.reason() + ": " + e.getMessage());
      return;
    }
    check("catch-stack snapshot succeeds", true, "");
    check("catch-stack geometry",
        frameNames(pre.framesBottomFirst()).equals(List.of("<stop>", "<mask>", "<catch>", "<apply/w>")),
        String.valueOf(frameNames(pre.framesBottomFirst())));
    Object payload = new Object();
    int st = RaiseOps.raise(f, payload);
    check("raise over catch returns RAISE", st == Abi.RAISE, String.valueOf(st));
    check("raised payload intact",
        f.raised != null && f.raised.payload() == payload, "payload");
    StackClone.Snapshot post;
    try {
      post = StackClone.snapshot(f);
    } catch (StackClone.CloneFailedException e) {
      check("post-raise snapshot succeeds", false, e.reason() + ": " + e.getMessage());
      return;
    }
    check("post-raise snapshot succeeds", true, "");
    check("pre-pass stops with handler on top",
        frameNames(post.framesBottomFirst()).equals(List.of("<stop>", "<mask>", "<catch>")),
        String.valueOf(frameNames(post.framesBottomFirst())));
    int again = RaiseOps.raise(f, payload);
    check("re-raise over handler returns RAISE", again == Abi.RAISE, String.valueOf(again));
    try {
      StackClone.Snapshot resteady = StackClone.snapshot(f);
      check("handler geometry steady",
          frameNames(resteady.framesBottomFirst()).equals(List.of("<stop>", "<mask>", "<catch>")),
          String.valueOf(frameNames(resteady.framesBottomFirst())));
    } catch (StackClone.CloneFailedException e) {
      check("re-raise snapshot succeeds", false, e.reason() + ": " + e.getMessage());
    }
  }

  private static List<String> frameNames(List<StackClone.Frame> frames) {
    ArrayList<String> names = new ArrayList<>(frames.size());
    for (StackClone.Frame fr : frames) {
      names.add(fr.info().name);
    }
    return names;
  }
}
