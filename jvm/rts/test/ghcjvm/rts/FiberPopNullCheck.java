// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.List;

/**
 * Alpha.1 perf lever 1 (RTS half) triad: eager nulling of popped
 * {@code Fiber.rs} reference slots.
 *
 * <ul>
 *   <li>Regression: every {@code rsp}-lowering pop path ({@link Fiber#popR},
 *       {@link Fiber#discardRefs}, {@link Fiber#popFrame},
 *       {@link Fiber#snapAndPop}, {@link Fiber#popThunkUpdatee},
 *       {@link Fiber#detachTopSlice}) leaves its abandoned slots null, so
 *       popped closures/CAFs never linger in {@code rs[rsp..]} past their
 *       semantic stack lifetime (INV-HEAP-002).</li>
 *   <li>Positive (+): popped slots read back null; a popped referent is
 *       weakly reachable (cleared after GC pressure); live slots and live
 *       loop state are untouched; {@code popFrame}/{@code snapAndPop} keep
 *       exact slot geometry (single-range consolidation).</li>
 *   <li>Negative (-): corrupt depths fail closed ({@code discardRefs(-1)},
 *       frame underflow, and null {@code Info} are refused deterministically
 *       with no slot mutation.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <rts>:<rts-test> ghcjvm.rts.FiberPopNullCheck}.
 */
public final class FiberPopNullCheck {
  private FiberPopNullCheck() {}

  private static int checks;

  private static final Code CODE = new Code() {
    @Override public int run(int label, Fiber fiber) {
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      throw new UnsupportedOperationException();
    }
  };

  public static void main(String[] args) throws Exception {
    regressionPopRNullsSlot();
    regressionDiscardRefsNullsRange();
    regressionPopFrameNullsSingleRange();
    regressionSnapAndPopNullsSingleRange();
    regressionPopThunkUpdateeNullsPair();
    regressionDetachTopSliceNullsRange();
    positiveWeakRefClearedAfterPop();
    positiveLiveSlotsUntouched();
    negativeDiscardRefsRefused();
    negativePopFrameRefused();
    System.out.println("FiberPopNullCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean condition) {
    checks++;
    if (!condition) {
      throw new AssertionError("FiberPopNullCheck: " + name);
    }
    System.out.println("PASS " + name);
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    if (!f.reserve(0, 32)) {
      throw new AssertionError("setup reserve: " + f.faultMessage());
    }
    return f;
  }

  private static Info frame(String name, int refSlots, int wordSlots) {
    return Info.block(CODE, 0, Abi.RETURN_POINT, name, 0, 0, wordSlots, refSlots);
  }

  // ---------------------------------------------------------- regression

  private static void regressionPopRNullsSlot() {
    Fiber f = fiber();
    Object v = new Object();
    f.pushR(v);
    int top = f.stackDepthRefs();
    Object out = f.popR();
    check("popR returns pushed value", out == v);
    check("popR nulls popped slot", f.rs[top - 1] == null);
    check("popR lowers depth", f.stackDepthRefs() == top - 1);
  }

  private static void regressionDiscardRefsNullsRange() {
    Fiber f = fiber();
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    f.pushR(a);
    f.pushR(b);
    f.pushR(c);
    int top = f.stackDepthRefs();
    f.discardRefs(3);
    check("discardRefs lowers depth by 3", f.stackDepthRefs() == top - 3);
    check("discardRefs nulls slot 0", f.rs[top - 3] == null);
    check("discardRefs nulls slot 1", f.rs[top - 2] == null);
    check("discardRefs nulls slot 2", f.rs[top - 1] == null);
  }

  private static void regressionPopFrameNullsSingleRange() {
    Fiber f = fiber();
    Object v0 = new Object();
    Object v1 = new Object();
    Info info = frame("popframe-null", 2, 1);
    f.pushR(v0);
    f.pushR(v1);
    f.pushInfo(info);
    f.pushW(7L);
    int top = f.stackDepthRefs();
    f.popFrame(info);
    check("popFrame lowers depth by 1+refs", f.stackDepthRefs() == top - 3);
    check("popFrame nulls Info slot", f.rs[top - 1] == null);
    check("popFrame nulls ref slot 0", f.rs[top - 3] == null);
    check("popFrame nulls ref slot 1", f.rs[top - 2] == null);
    // Zero-ref frame: the Info slot alone is nulled.
    Info bare = frame("popframe-bare", 0, 0);
    f.pushInfo(bare);
    int top2 = f.stackDepthRefs();
    f.popFrame(bare);
    check("popFrame bare lowers depth by 1", f.stackDepthRefs() == top2 - 1);
    check("popFrame bare nulls Info slot", f.rs[top2 - 1] == null);
  }

  private static void regressionSnapAndPopNullsSingleRange() {
    Fiber f = fiber();
    Object v0 = new Object();
    Object v1 = new Object();
    Info info = frame("snap-null", 2, 1);
    f.pushR(v0);
    f.pushR(v1);
    f.pushInfo(info);
    f.pushW(9L);
    int top = f.stackDepthRefs();
    ApStack.FrameSnap snap = f.snapAndPop(info);
    check("snapAndPop preserves ref 0", snap.refs[0] == v0);
    check("snapAndPop preserves ref 1", snap.refs[1] == v1);
    check("snapAndPop preserves word", snap.words[0] == 9L);
    check("snapAndPop lowers depth by 1+refs", f.stackDepthRefs() == top - 3);
    check("snapAndPop nulls Info slot", f.rs[top - 1] == null);
    check("snapAndPop nulls ref slot 0", f.rs[top - 3] == null);
    check("snapAndPop nulls ref slot 1", f.rs[top - 2] == null);
  }

  private static void regressionPopThunkUpdateeNullsPair() {
    Fiber f = fiber();
    Object updatee = new Object();
    f.pushR(updatee);
    f.pushInfo(ThunkUpdate.frame());
    int top = f.stackDepthRefs();
    Object out = f.popThunkUpdatee();
    check("popThunkUpdatee returns updatee", out == updatee);
    check("popThunkUpdatee nulls updatee slot", f.rs[top - 2] == null);
    check("popThunkUpdatee nulls Info slot", f.rs[top - 1] == null);
    check("popThunkUpdatee lowers depth by 2", f.stackDepthRefs() == top - 2);
  }

  private static void regressionDetachTopSliceNullsRange() {
    Fiber f = fiber();
    Object a = new Object();
    f.pushW(1L);
    f.pushR(a);
    f.pushInfo(frame("detach-null", 0, 0));
    int wsp = f.stackDepthWords();
    int rsp = f.stackDepthRefs();
    f.detachTopSlice(wsp, rsp, 1, 2);
    check("detachTopSlice lowers ref depth by 2", f.stackDepthRefs() == rsp - 2);
    check("detachTopSlice nulls slice slot 0", f.rs[rsp - 2] == null);
    check("detachTopSlice nulls slice slot 1", f.rs[rsp - 1] == null);
  }

  // ---------------------------------------------------------- positive

  private static void positiveWeakRefClearedAfterPop() {
    Fiber f = fiber();
    Object referent = new Object();
    WeakReference<Object> weak = new WeakReference<>(referent);
    f.pushR(referent);
    int top = f.stackDepthRefs();
    // Strong refs held by locals until the pop; then only the weak ref stays.
    Object popped = f.popR();
    check("weak test popped identity", popped == referent);
    check("weak test slot nulled", f.rs[top - 1] == null);
    referent = null;
    popped = null;
    // Bounded GC pressure: the nulled slot must not root the referent, so a
    // bounded number of allocation/GC rounds clears the weak reference.
    List<byte[]> pressure = new ArrayList<>();
    boolean cleared = false;
    for (int i = 0; i < 20 && !cleared; i++) {
      try {
        pressure.add(new byte[1 << 20]);
      } catch (OutOfMemoryError oom) {
        pressure.clear();
      }
      System.gc();
      cleared = weak.get() == null;
    }
    pressure.clear();
    check("popped referent weakly reachable (no stack retention)", cleared);
  }

  private static void positiveLiveSlotsUntouched() {
    Fiber f = fiber();
    Object live0 = new Object();
    Object live1 = new Object();
    Object dead = new Object();
    f.pushR(live0);
    f.pushR(live1);
    f.pushR(dead);
    f.popR();
    check("live slot 0 intact after neighbor pop", f.rs[0] == live0);
    check("live slot 1 intact after neighbor pop", f.rs[1] == live1);
    check("dead slot nulled", f.rs[2] == null);
  }

  // ---------------------------------------------------------- negative

  private static void negativeDiscardRefsRefused() {
    Fiber f = fiber();
    f.pushR(new Object());
    int depth = f.stackDepthRefs();
    try {
      f.discardRefs(-1);
      throw new AssertionError("discardRefs(-1) admitted");
    } catch (IllegalStateException expected) {
      checks++;
      System.out.println("PASS discardRefs negative count refused");
    }
    check("discardRefs refusal mutates nothing", f.stackDepthRefs() == depth);
    try {
      f.discardRefs(depth + 1);
      throw new AssertionError("discardRefs over-depth admitted");
    } catch (IllegalStateException expected) {
      checks++;
      System.out.println("PASS discardRefs over-depth refused");
    }
    check("discardRefs over-depth mutates nothing", f.stackDepthRefs() == depth);
  }

  private static void negativePopFrameRefused() {
    Fiber f = fiber();
    try {
      f.popFrame(null);
      throw new AssertionError("popFrame(null) admitted");
    } catch (NullPointerException expected) {
      checks++;
      System.out.println("PASS popFrame null Info refused");
    }
    Info info = frame("popframe-corrupt", 4, 0);
    f.pushR(new Object());
    int depth = f.stackDepthRefs();
    try {
      f.popFrame(info);
      throw new AssertionError("popFrame corrupt-depth admitted");
    } catch (IllegalStateException expected) {
      checks++;
      System.out.println("PASS popFrame corrupt depth refused");
    }
    check("popFrame refusal mutates nothing", f.stackDepthRefs() == depth);
  }
}
