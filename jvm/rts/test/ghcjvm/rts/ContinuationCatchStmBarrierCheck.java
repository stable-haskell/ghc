// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused invalid-boundary regression: {@link CatchStmFrame} is an exact
 * illegal-capture barrier for {@link ContinuationCapture}.
 *
 * <p>Pinned {@code rts/Continuation.c:95-102} rejects {@code CATCH_STM_FRAME}
 * before a matching prompt. {@link CatchStmFrame#frame()} is a {@code
 * RETURN_POINT} with 3REF, so without an exact identity barrier it would be
 * copied as an ordinary return frame, retaining and replaying its
 * parent/action/handler payload. This check proves the exact barrier rejects
 * and leaves the live stack untouched. Lawful capture behavior is proven by
 * the byte-identical native27 fixture runs, not by this invalid-boundary
 * check.
 */
public final class ContinuationCatchStmBarrierCheck {
  private ContinuationCatchStmBarrierCheck() {}

  private static int checks;

  private static void check(String why, boolean ok) {
    if (!ok) {
      throw new AssertionError(why);
    }
    checks++;
  }

  public static void main(String[] args) {
    Info barrier = CatchStmFrame.frame();
    check("catchStm frame is a return point", barrier.kind == Abi.RETURN_POINT);
    check("catchStm frame has no word slots", barrier.wordSlots == 0);
    check("catchStm frame has three ref slots", barrier.refSlots == 3);

    PromptTag tag = PromptTag.fresh();
    Fiber f = new Fiber(10_000, 128, true);
    f.pushInfo(Stop.frame(0, 0));
    check("prompt reserve", f.reserve(0, 2));
    f.pushR(tag);
    f.pushInfo(PromptFrame.frame());

    Object parent = new Object();
    Object action = new Object();
    Object handler = new Object();
    check("catchStm reserve", f.reserve(0, 4));
    f.pushR(parent);
    f.pushR(action);
    f.pushR(handler);
    f.pushInfo(barrier);

    int words = f.stackDepthWords();
    int refs = f.stackDepthRefs();
    try {
      ContinuationCapture.prepare(f, tag);
      throw new AssertionError("capture crossed CatchStmFrame barrier");
    } catch (ContinuationCapture.Rejected expected) {
      check("barrier reason is exact",
          "capture barrier before matching prompt".equals(expected.getMessage()));
      check("barrier rejection preserves stack",
          f.topInfo() == barrier && f.stackDepthWords() == words
              && f.stackDepthRefs() == refs);
    }
    System.out.println("ContinuationCatchStmBarrierCheck PASS " + checks);
  }
}
