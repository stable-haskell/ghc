// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * S1-VT replay boundedness: an async-suspended innermost thunk replays its
 * resume snap without round-tripping 64 words + 65 refs through the
 * slot-counted stack ({@code ApStack} direct register install). Covers the
 * single-void replay, deep void-frame stacks at the exact 64-slot boundary
 * (fit completes; one over raises at entry with the suspension intact), a
 * lone-resume-chunk force, and malformed resume images (named faults).
 */
public final class ApStackResumeBoundCheck {
  private ApStackResumeBoundCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    loneVoidReplay();
    deepVoidBoundary();
    loneResumeChunk();
    badResumeImageFaults();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("apstack-resume-bound-cases " + passed);
  }

  /**
   * One void frame between the update frames: package via throwTo, re-force
   * the outer thunk, and the counted effect runs exactly once to DONE on a
   * 64-slot fiber while the outer body never runs.
   */
  private static void loneVoidReplay() {
    Scheduler s = new Scheduler(1);
    try {
      AtomicInteger effect = new AtomicInteger();
      AtomicInteger outerRuns = new AtomicInteger();
      AtomicInteger innerRuns = new AtomicInteger();
      CountAct act = new CountAct(effect);
      PapThunk innerBody = new PapThunk(Pap.ofFunction(act.self()), innerRuns);
      Thunk inner = new Thunk(innerBody.self());
      Thunk outer = new Thunk(new OuterSentinel(outerRuns).self());
      if (!inner.tryClaimForTest() || !outer.tryClaimForTest()) {
        check("resume-bound: lone claim", false, "claim failed");
        return;
      }
      Fiber f = newUnqueued(s);
      f.mask = Abi.UNMASKED;
      TakeEx handler = new TakeEx();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "rb-h", 0, 0, 0, 0);
      if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
        check("resume-bound: lone catch push", false, "reserve failed");
        return;
      }
      outer.installUpdateFrameForTest(f);
      if (!f.reserve(0, 1)) {
        check("resume-bound: lone void reserve", false, String.valueOf(f.faultMessage()));
        return;
      }
      f.pushInfo(ApplyFrame.voidFrame());
      inner.installUpdateFrameForTest(f);
      f.next = innerBody.self();
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, "rb-v"), "rb-v");
      int st = Dispatcher.run(f);
      boolean packaged = inner.stateAcquire() == Thunk.INDIRECTION
          && inner.payload() instanceof ApStack
          && outer.stateAcquire() == Thunk.INDIRECTION
          && outer.payload() instanceof ApStack;
      check("resume-bound: lone throwTo packages both thunks",
          packaged && handler.saw.get() && st == Abi.DONE,
          "st=" + st + " saw=" + handler.saw.get());
      if (!packaged) {
        return;
      }
      check("resume-bound: lone effect quiet before the re-force",
          effect.get() == 0 && innerRuns.get() == 0 && outerRuns.get() == 0,
          "effect=" + effect.get() + " inner=" + innerRuns.get() + " outer=" + outerRuns.get());
      Fiber g = newUnqueued(s);
      g.next = new ForceThunk(outer).entry();
      int st2 = Dispatcher.run(g);
      check("resume-bound: lone replay reaches DONE with the effect once",
          st2 == Abi.DONE && effect.get() == 1 && innerRuns.get() == 1 && g.w[0] == 7,
          "st=" + st2 + " effect=" + effect.get() + " inner=" + innerRuns.get()
              + " w0=" + g.w[0] + " fault=" + g.faultMessage());
      check("resume-bound: lone outer body never ran", outerRuns.get() == 0,
          "outerRuns=" + outerRuns.get());
      check("resume-bound: lone replay depth stays within the lane",
          g.stackDepthRefs() <= 64 && g.stackDepthWords() <= 64,
          "refs=" + g.stackDepthRefs() + " words=" + g.stackDepthWords());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; Dispatcher-only path.
      }
    }
  }

  /**
   * Adjacent void-replay boundary: K void frames between the update frames.
   * At the exact fit the replay completes with the effect once; one void
   * deeper the inner entry pre-reserve refuses (the entered outer re-claim
   * reverts per D-180 P1 over a fresh suspension with the inner suspension
   * intact); three deeper the outer entry pre-reserve refuses with the outer
   * suspension intact. Either way no body runs and the replay never grows
   * past the lane.
   */
  private static void deepVoidBoundary() {
    int entry = measureReplayEntryDepth();
    // The inner entry pre-reserve binds first: entry + UPDATE + K voids +
    // the 2-slot resume marker + UPDATE + spill headroom == 64.
    int fitVoids = 64 - entry - 2 - 2 - 2 - 2;
    check("resume-bound: deep fit is a deep stack", fitVoids >= 16, "voids=" + fitVoids);
    deepVoidAt(fitVoids, 0);
    deepVoidAt(fitVoids + 1, 1);
    deepVoidAt(fitVoids + 3, 2);
  }

  private static void deepVoidAt(int voids, int mode) {
    String tag = "deep-" + voids + (mode == 0 ? "-fit" : mode == 1 ? "-over-inner" : "-over-outer");
    Scheduler s = new Scheduler(1);
    try {
      AtomicInteger effect = new AtomicInteger();
      AtomicInteger innerRuns = new AtomicInteger();
      AtomicInteger outerRuns = new AtomicInteger();
      CountAct act = new CountAct(effect);
      PapThunk innerBody = new PapThunk(Pap.ofFunction(act.self()), innerRuns);
      Thunk inner = new Thunk(innerBody.self());
      Thunk outer = new Thunk(new OuterSentinel(outerRuns).self());
      if (!inner.tryClaimForTest() || !outer.tryClaimForTest()) {
        check("resume-bound: " + tag + " claim", false, "claim failed");
        return;
      }
      Fiber f = newUnqueued(s);
      f.mask = Abi.UNMASKED;
      TakeEx handler = new TakeEx();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "rb-dh", 0, 0, 0, 0);
      if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
        check("resume-bound: " + tag + " catch push", false, "reserve failed");
        return;
      }
      outer.installUpdateFrameForTest(f);
      for (int i = 0; i < voids; i++) {
        if (!f.reserve(0, 1)) {
          check("resume-bound: " + tag + " void reserve", false, String.valueOf(f.faultMessage()));
          return;
        }
        f.pushInfo(ApplyFrame.voidFrame());
      }
      inner.installUpdateFrameForTest(f);
      f.next = innerBody.self();
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, "rb-d"), "rb-d");
      int st = Dispatcher.run(f);
      boolean packaged = inner.stateAcquire() == Thunk.INDIRECTION
          && inner.payload() instanceof ApStack
          && outer.stateAcquire() == Thunk.INDIRECTION
          && outer.payload() instanceof ApStack;
      check("resume-bound: " + tag + " packages both thunks",
          packaged && handler.saw.get() && st == Abi.DONE, "st=" + st);
      if (!packaged) {
        return;
      }
      ApStack frozenOuter = (ApStack) outer.payload();
      ApStack frozenInner = (ApStack) inner.payload();
      Fiber g = newUnqueued(s);
      NoteDown replayHandler = new NoteDown();
      if (!CatchFrame.push(g, replayHandler.self(), Abi.UNMASKED)) {
        check("resume-bound: " + tag + " replay catch push", false, "reserve failed");
        return;
      }
      g.next = new ForceThunk(outer).entry();
      int st2 = Dispatcher.run(g);
      if (mode == 0) {
        check("resume-bound: " + tag + " exact fit replays to DONE",
            st2 == Abi.DONE && effect.get() == 1 && innerRuns.get() == 1 && g.w[0] == 7
                && replayHandler.got == null,
            "st=" + st2 + " effect=" + effect.get() + " inner=" + innerRuns.get()
                + " w0=" + g.w[0] + " got=" + replayHandler.got
                + " fault=" + g.faultMessage());
        check("resume-bound: " + tag + " outer body never ran", outerRuns.get() == 0,
            "outerRuns=" + outerRuns.get());
      } else if (mode == 1) {
        check("resume-bound: " + tag + " inner overflow reaches the handler",
            st2 == Abi.DONE && replayHandler.got == RtsExceptions.stackOverflow(),
            "st=" + st2 + " got=" + replayHandler.got + " fault=" + g.faultMessage());
        // D-180 P1: the unwind crosses the outer UPDATE after its suspension
        // was entered, so the revert preserves the suspension over a fresh
        // ApStack (single-entry: the entered instance never runs twice)
        // instead of UNEVALUATED. A roomier re-force resumes it exactly once.
        Object reverted = outer.payload();
        check("resume-bound: " + tag + " outer reverts, inner suspension intact",
            outer.stateAcquire() == Thunk.INDIRECTION && reverted instanceof ApStack fresh
                && fresh != frozenOuter && !fresh.isEntered()
                && fresh.frames().equals(frozenOuter.frames())
                && inner.stateAcquire() == Thunk.INDIRECTION
                && inner.payload() == frozenInner,
            "outer=" + outer.stateAcquire() + " inner=" + inner.stateAcquire());
        check("resume-bound: " + tag + " no body ran on refusal",
            effect.get() == 0 && innerRuns.get() == 0 && outerRuns.get() == 0,
            "effect=" + effect.get() + " inner=" + innerRuns.get()
                + " outer=" + outerRuns.get());
      } else {
        check("resume-bound: " + tag + " outer overflow reaches the handler",
            st2 == Abi.DONE && replayHandler.got == RtsExceptions.stackOverflow(),
            "st=" + st2 + " got=" + replayHandler.got + " fault=" + g.faultMessage());
        check("resume-bound: " + tag + " outer suspension intact after entry overflow",
            outer.stateAcquire() == Thunk.INDIRECTION && outer.payload() == frozenOuter,
            "state=" + outer.stateAcquire());
        check("resume-bound: " + tag + " no body ran on refusal",
            effect.get() == 0 && innerRuns.get() == 0 && outerRuns.get() == 0,
            "effect=" + effect.get() + " inner=" + innerRuns.get()
                + " outer=" + outerRuns.get());
      }
      check("resume-bound: " + tag + " replay depth stays within the lane",
          g.stackDepthRefs() <= 64 && g.stackDepthWords() <= 64,
          "refs=" + g.stackDepthRefs() + " words=" + g.stackDepthWords());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; Dispatcher-only path.
      }
    }
  }

  /**
   * A lone resume chunk (no void frame, no outer thunk): forcing the
   * suspended thunk installs the registers and finishes the body to DONE
   * with the thunk updated.
   */
  private static void loneResumeChunk() {
    Scheduler s = new Scheduler(1);
    try {
      AtomicInteger innerRuns = new AtomicInteger();
      CountAct act = new CountAct(new AtomicInteger());
      PapThunk innerBody = new PapThunk(Pap.ofFunction(act.self()), innerRuns);
      Thunk inner = new Thunk(innerBody.self());
      if (!inner.tryClaimForTest()) {
        check("resume-bound: solo claim", false, "claim failed");
        return;
      }
      Fiber f = newUnqueued(s);
      f.mask = Abi.UNMASKED;
      TakeEx handler = new TakeEx();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "rb-sh", 0, 0, 0, 0);
      if (!CatchFrame.push(f, handler.self, Abi.UNMASKED)) {
        check("resume-bound: solo catch push", false, "reserve failed");
        return;
      }
      inner.installUpdateFrameForTest(f);
      f.next = innerBody.self();
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, "rb-s"), "rb-s");
      int st = Dispatcher.run(f);
      boolean packaged =
          inner.stateAcquire() == Thunk.INDIRECTION && inner.payload() instanceof ApStack;
      check("resume-bound: solo throwTo packages the thunk",
          packaged && handler.saw.get() && st == Abi.DONE, "st=" + st);
      if (!packaged) {
        return;
      }
      Fiber g = newUnqueued(s);
      g.next = new ForceThunk(inner).entry();
      int st2 = Dispatcher.run(g);
      check("resume-bound: solo replay finishes the body to DONE",
          st2 == Abi.DONE && innerRuns.get() == 1 && g.r[0] instanceof Pap
              && inner.payload() == g.r[0],
          "st=" + st2 + " inner=" + innerRuns.get() + " r0=" + g.r[0]
              + " fault=" + g.faultMessage());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; Dispatcher-only path.
      }
    }
  }

  /** Malformed resume images fault loudly instead of corrupting registers. */
  private static void badResumeImageFaults() {
    // Non-trailing resume snap: a real register image below another frame.
    Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    probe.pushInfo(Stop.frame(0, 0));
    probe.next = Info.block(new DoneCode(), 0, Abi.FUNCTION, "rb-pb", 0, 0, 0, 0);
    ApStack.FrameSnap real = probe.resumeSnap();
    ApStack.FrameSnap top =
        new ApStack.FrameSnap(new DoneCode().self(), new long[0], new Object[0]);
    ApStack early = new ApStack(List.of(real, top));
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    g.pushInfo(Stop.frame(0, 0));
    g.next = early.entry();
    int st = Dispatcher.run(g);
    check("resume-bound: non-trailing resume snap faults",
        st == Abi.FAULT && "ApStack resume snap is not the top frame".equals(g.faultMessage()),
        "st=" + st + " fault=" + g.faultMessage());
    // Wrong-shape register image in the trailing position.
    ApStack short_ = new ApStack(List.of(
        new ApStack.FrameSnap(AsyncResume.frame(), new long[3], new Object[3])));
    Fiber h = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    h.pushInfo(Stop.frame(0, 0));
    h.next = short_.entry();
    int st2 = Dispatcher.run(h);
    check("resume-bound: bad register image faults",
        st2 == Abi.FAULT && "ApStack resume snap has a bad register image".equals(h.faultMessage()),
        "st=" + st2 + " fault=" + h.faultMessage());
  }

  /** Replay-fiber entry depth: Stop plus the replay catch frame. */
  private static int measureReplayEntryDepth() {
    Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    probe.pushInfo(Stop.frame(0, 0));
    NoteDown h = new NoteDown();
    if (!CatchFrame.push(probe, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("replay-depth probe catch push failed");
    }
    return probe.stackDepthRefs();
  }

  private static Fiber newUnqueued(Scheduler s) {
    Fiber f = s.newFiber(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.remove(f);
    }
    f.yieldToScheduler = false;
    return f;
  }

  /** The 1-void action whose entry is the counted effect. */
  private static final class CountAct extends Code {
    private final AtomicInteger effect;
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "rb-act", 0, 0, 1, 0, 0);

    CountAct(AtomicInteger effect) {
      this.effect = effect;
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      effect.incrementAndGet();
      f.w[0] = 7;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Inner thunk body yielding the 1-void PAP. */
  private static final class PapThunk extends Code {
    private final Pap pap;
    private final AtomicInteger runs;
    private final Info self = Info.thunk(this, 0, "rb-inner");

    PapThunk(Pap pap, AtomicInteger runs) {
      this.pap = pap;
      this.runs = runs;
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      f.r[0] = pap;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Outer thunk body; must never run (suspend/resume, not re-run). */
  private static final class OuterSentinel extends Code {
    private final AtomicInteger runs;
    private final Info self = Info.thunk(this, 0, "rb-outer");

    OuterSentinel(AtomicInteger runs) {
      this.runs = runs;
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      return f.fault("resume-bound: outer body re-ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** ENTER a thunk (re-force). */
  private static final class ForceThunk extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "rb-enter", 0, 0, 0, 0);

    ForceThunk(Thunk thunk) {
      this.thunk = thunk;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class TakeEx extends Code {
    final AtomicBoolean saw = new AtomicBoolean();
    Info self;

    @Override
    public int run(int label, Fiber f) {
      saw.set(!(f.r[0] instanceof HsException));
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class NoteDown extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "rb-rec", 0, 0, 0, 0);
    Object got;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class DoneCode extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "rb-done", 0, 0, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
