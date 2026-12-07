// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;

/**
 * W182: eager reference-slot nulling on every {@code Fiber} refStack
 * ({@code rs}) pop/truncate path (GC space-leak elimination, INV-HEAP-002).
 *
 * <p>Every slot popped or truncated off the live extent {@code [0, rsp)} must
 * be nulled eagerly so HotSpot's OopMap never retains dead Haskell
 * thunks/CAFs after pops or stack shrinks. Covered paths: {@link Fiber#popR},
 * {@link Fiber#popFrame}, {@link Fiber#popThunkUpdatee}, {@link
 * Fiber#discardRefs}, {@link Fiber#detachTopSlice}, the exception-cut
 * bulk skips ({@link Fiber#skipDefaultFramesToNextSpecial} and the
 * {@code raise} fast/slow walks, drained here exactly like {@link
 * Dispatcher}'s unwind loop), and the {@link Fiber#restoreDebugSnapshot}
 * shrink. Live slots below {@code rsp} are never cleared early: a popped
 * value is returned identically, and a live stack entry keeps a {@code
 * WeakReference} target strongly reachable across full GCs (the negative
 * leg: clearing before pop, or clearing an active frame, would collect a
 * live root).
 *
 * <p>Legs print {@code ok <leg>} or {@code NOT OK <leg>: <detail>} and the
 * main exits 1 on any failure.
 */
public final class RefStackNullCheck {
  private RefStackNullCheck() {}

  private static int failures;

  private static void check(String leg, boolean cond, String detail) {
    if (cond) {
      System.out.println("ok " + leg);
    } else {
      failures++;
      System.out.println("NOT OK " + leg + ": " + detail);
    }
  }

  private static final Info BOX_INFO =
      Info.constructor("RefStackNull.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  /** A default-unwind return point (no {@link Code#unwind} override). */
  private static final class Nop extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered refstack-null nop");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final Nop NOP = new Nop();

  private static Info frame0W1R(String name) {
    return Info.block(NOP, 0, Abi.RETURN_POINT, name, 0, 0, 0, 1);
  }

  private static final Info THUNK_INFO =
      Info.block(NOP, 0, Abi.THUNK, "refstack-null-thunk", 0, 0, 0, 0);

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void gcBurst(int rounds) {
    for (int i = 0; i < rounds; i++) {
      System.gc();
      try {
        Thread.sleep(10);
      } catch (InterruptedException ignored) {
        Thread.currentThread().interrupt();
      }
    }
  }

  /** Single pop nulls exactly the popped slot and returns it identically. */
  private static void popNullsSlot() {
    Fiber f = fresh();
    Con a = box("pop-a");
    Con b = box("pop-b");
    f.pushR(a);
    f.pushR(b);
    int top = f.rsp;
    Object out = f.popR();
    check("pop.returns-top", out == b, "popped=" + out);
    check("pop.nulls-slot", f.rs[top - 1] == null, "rs[" + (top - 1) + "] retained");
    check("pop.keeps-live", f.rs[top - 2] == a, "live slot disturbed");
    check("pop.depth", f.rsp == top - 1, "rsp=" + f.rsp);
    f.popR();
  }

  /** Bulk frame pop nulls the Info slot plus every frame ref slot. */
  private static void popFrameNullsRange() {
    Fiber f = fresh();
    Info fr = Info.block(NOP, 0, Abi.RETURN_POINT, "refstack-null-f2", 0, 0, 1, 2);
    Con c1 = box("frame-c1");
    Con c2 = box("frame-c2");
    int w0 = f.stackDepthWords();
    f.pushW(7L);
    f.pushR(c1);
    f.pushR(c2);
    f.pushInfo(fr);
    int top = f.rsp;
    f.popFrame(fr);
    boolean nulled = f.rs[top - 1] == null && f.rs[top - 2] == null && f.rs[top - 3] == null;
    check("popFrame.nulls-range", nulled, "frame slots retained");
    check("popFrame.depth",
        f.rsp == top - 3 && f.stackDepthWords() == w0, "rsp=" + f.rsp);
  }

  /** Two-slot update pop nulls both the updatee and the marker. */
  private static void popThunkUpdateeNullsPair() {
    Fiber f = fresh();
    Thunk t = new Thunk(THUNK_INFO);
    f.pushR(t);
    f.pushInfo(ThunkUpdate.frame());
    int top = f.rsp;
    Object raw = f.popThunkUpdatee();
    check("updatee.returns-thunk", raw == t, "raw=" + raw);
    check("updatee.nulls-pair", f.rs[top - 1] == null && f.rs[top - 2] == null,
        "update slots retained");
    check("updatee.depth", f.rsp == top - 2, "rsp=" + f.rsp);
  }

  /** Bulk discard nulls exactly the dropped range. */
  private static void discardRefsNullsRange() {
    Fiber f = fresh();
    Con keep = box("discard-keep");
    Con d1 = box("discard-1");
    Con d2 = box("discard-2");
    f.pushR(keep);
    f.pushR(d1);
    f.pushR(d2);
    int top = f.rsp;
    f.discardRefs(2);
    check("discard.nulls-range", f.rs[top - 1] == null && f.rs[top - 2] == null,
        "discarded slots retained");
    check("discard.keeps-live", f.rs[top - 3] == keep, "live slot disturbed");
    check("discard.depth", f.rsp == top - 2, "rsp=" + f.rsp);
    f.popR();
  }

  /** Continuation-slice detach nulls the dropped reference slots. */
  private static void detachTopSliceNulls() {
    Fiber f = fresh();
    f.pushW(11L);
    Con x = box("detach-x");
    f.pushR(x);
    int w0 = f.stackDepthWords();
    int r0 = f.rsp;
    f.detachTopSlice(w0, r0, 1, 1);
    check("detach.nulls-slot", f.rs[r0 - 1] == null, "detached slot retained");
    check("detach.depth", f.rsp == r0 - 1 && f.stackDepthWords() == w0 - 1,
        "rsp=" + f.rsp);
  }

  /**
   * Exception cut: default frames above a catch are bulk-skipped with every
   * skipped slot nulled, stopping with the handler on top.
   */
  private static void exceptionCutNullsSkipped() {
    Fiber f = fresh();
    f.pushInfo(CatchFrame.frame());
    int catchRsp = f.rsp;
    Info f0 = frame0W1R("refstack-null-cut0");
    Info f1 = frame0W1R("refstack-null-cut1");
    f.pushR(box("cut-p0"));
    f.pushContinuation(f0);
    f.pushR(box("cut-p1"));
    f.pushContinuation(f1);
    int topRsp = f.rsp;
    boolean took = f.skipDefaultFramesToNextSpecial();
    check("cut.skip-took", took, "bulk skip declined");
    check("cut.rsp", f.rsp == catchRsp, "rsp=" + f.rsp + " catchRsp=" + catchRsp);
    boolean nulled = true;
    for (int k = catchRsp; k < topRsp; k++) {
      if (f.rs[k] != null) {
        nulled = false;
        break;
      }
    }
    check("cut.nulls-skipped", nulled, "skipped frame slots retained");
    check("cut.catch-on-top", f.topInfo() == CatchFrame.frame(), "top=" + f.topInfo());
  }

  /**
   * Full {@code raise} over default frames above a catch: whatever the
   * pre-pass consumes plus the dispatcher-loop drain (default {@code
   * popFrame} pops) leaves zero stale slots, the handler on top, and the
   * exception intact (INV-STACK-002/003: safe-point and handler state
   * preserved; only dead slots are cleared).
   */
  private static void raiseCutNullsSkipped() {
    Fiber f = fresh();
    f.pushInfo(CatchFrame.frame());
    int catchRsp = f.rsp;
    Info f0 = frame0W1R("refstack-null-raise0");
    Info f1 = frame0W1R("refstack-null-raise1");
    f.pushR(box("raise-p0"));
    f.pushContinuation(f0);
    f.pushR(box("raise-p1"));
    f.pushContinuation(f1);
    int topRsp = f.rsp;
    HsException ex = new HsException(HsException.USER, "boom");
    int st = f.raise(ex);
    check("raise.status", st == Abi.RAISE, "status=" + st);
    check("raise.raised-intact", f.raised == ex, "raised disturbed");
    // The dispatcher's frame-by-frame loop for any default frames the
    // pre-pass left standing (declined fast path leaves the stack
    // untouched for exactly this loop).
    while (f.rsp > catchRsp) {
      f.popR();
    }
    boolean nulled = true;
    for (int k = catchRsp; k < topRsp; k++) {
      if (f.rs[k] != null) {
        nulled = false;
        break;
      }
    }
    check("raise.nulls-skipped", nulled, "cut frame slots retained");
    check("raise.rsp", f.rsp == catchRsp, "rsp=" + f.rsp);
    check("raise.catch-on-top", f.topInfo() == CatchFrame.frame(), "top=" + f.topInfo());
  }

  /** Snapshot-restore shrink nulls every truncated slot, keeps the prefix. */
  private static void restoreShrinkNulls() {
    Fiber f = fresh();
    Info keep = frame0W1R("refstack-null-keep");
    Con k1 = box("shrink-k1");
    f.pushR(k1);
    f.pushInfo(keep);
    int keepRsp = f.rsp;
    Fiber.DebugState d = f.captureDebugSnapshot();
    Info g1 = frame0W1R("refstack-null-grown1");
    Info g2 = frame0W1R("refstack-null-grown2");
    f.pushR(box("shrink-x1"));
    f.pushContinuation(g1);
    f.pushR(box("shrink-x2"));
    f.pushContinuation(g2);
    int grownRsp = f.rsp;
    boolean ok = f.restoreDebugSnapshot(d);
    check("shrink.restored", ok && f.rsp == keepRsp, "ok=" + ok + " rsp=" + f.rsp);
    boolean nulled = true;
    for (int k = keepRsp; k < grownRsp; k++) {
      if (f.rs[k] != null) {
        nulled = false;
        break;
      }
    }
    check("shrink.nulls-truncated", nulled, "truncated slots retained");
    check("shrink.keeps-prefix", f.rs[keepRsp - 1] == keep && f.rs[keepRsp - 2] == k1,
        "live prefix disturbed");
  }

  /** A popped Con becomes collectable: no stale stack root pins it. */
  private static void poppedCollectable() {
    Fiber f = fresh();
    Con victim = box("gc-victim");
    f.pushR(victim);
    f.popR();
    WeakReference<Object> wr = new WeakReference<>(victim);
    victim = null;
    for (int i = 0; i < 10 && wr.get() != null; i++) {
      gcBurst(1);
    }
    check("gc.popped-collectable", wr.get() == null, "popped Con still strongly reachable");
  }

  /**
   * Negative: a live stack entry stays strongly reachable (no clearing
   * before pop, no clearing of an active frame drops a live root).
   */
  private static void liveStaysReachable() {
    Fiber f = fresh();
    f.pushR(box("gc-live"));
    int slot = f.rsp - 1;
    // The stack slot is the only strong root: the WeakReference is built
    // straight off the slot with no local retaining the Con.
    WeakReference<Object> wr = new WeakReference<>(f.rs[slot]);
    gcBurst(5);
    Object seen = wr.get();
    check("gc.live-pinned", seen != null, "live stack entry collected while active");
    check("gc.live-slot-intact", seen != null && f.rs[slot] == seen,
        "live slot nulled while active");
    f.popR();
  }

  public static void main(String[] args) {
    popNullsSlot();
    popFrameNullsRange();
    popThunkUpdateeNullsPair();
    discardRefsNullsRange();
    detachTopSliceNulls();
    exceptionCutNullsSkipped();
    raiseCutNullsSkipped();
    restoreShrinkNulls();
    poppedCollectable();
    liveStaysReachable();
    if (failures != 0) {
      System.out.println("refstack-null-cases FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("refstack-null-cases ok");
  }
}
