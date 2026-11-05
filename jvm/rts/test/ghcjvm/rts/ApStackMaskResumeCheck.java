// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * D-030 focused component regression: JVM AP_STACK masking parity with the pinned
 * native oracle.
 *
 * <p>Pinned oracle (never edited here): {@code
 * tests/e2e/fixtures/ap_stack_mask_resume/Main.hs} and {@code
 * .../demo-e2e-jbrhejos/TestCase.runTest/native-observations.json} (O0 and O1
 * identical). Independently observed named masks to reproduce:
 * UnmaskedResume: initial-inner=MaskedInterruptible, before=Unmasked, body=Unmasked,
 * afterInner=Unmasked, after=Unmasked, outside=Unmasked. UninterruptibleResume:
 * initial-inner=MaskedInterruptible, before=MaskedUninterruptible,
 * body=MaskedUninterruptible, afterInner=Unmasked, after=Unmasked, outside=Unmasked.
 * Prefix once / suffix zero at interrupt, then 1/1 after resume; third force shares.
 *
 * <p>For this pinned scenario, no universal captured-mask restore is assumed.
 * Resumed code observes the RESUMER (ambient) mask ({@link ApStack} entry restores
 * the chunk and never applies captured masks), and the captured mask-frame exit
 * restore may clobber the resumer mask back to the ambient value it saved
 * ({@link MaskFrame#run} restores the saved word on return). Both mechanics are
 * asserted by value below.
 *
 * <p>Real paths only: real {@code Thunk.enter} UPDATE claim, real {@link MaskFrame}
 * push, a REAL parked {@link MVar} take (proven take-park shape), a REAL throwTo
 * delivery (enqueue plus the real raise gate; never a hand-set deliveringAsync
 * flag), real {@link AsyncUnwind} publication including the mask snap, handler
 * delivery outside UPDATE with payload identity, then AP_STACK re-entry on a
 * resumer under Unmasked (case U) and under MaskedUninterruptible (case MU, via
 * the resumer's own outer mask frame).
 *
 * <p>Status: Root strict compilation and all 44 checks PASS against the unchanged,
 * hash-bound RTS, matching the independently observed named masks for both
 * resumer modes. No production change or assertion weakening was needed.
 * This is runtime component coverage; compiled-Haskell/JVM comparison remains
 * separate from this check.
 */
public final class ApStackMaskResumeCheck {
  private ApStackMaskResumeCheck() {}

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

  private enum Mode {
    U(Abi.UNMASKED, "UnmaskedResume"),
    MU(Abi.MASKED_UNINTERRUPTIBLE, "UninterruptibleResume");

    final int resumerMask;
    final String label;

    Mode(int resumerMask, String label) {
      this.resumerMask = resumerMask;
      this.label = label;
    }
  }

  private static String maskName(int mask) {
    if (mask == Abi.UNMASKED) {
      return "Unmasked";
    }
    if (mask == Abi.MASKED_INTERRUPTIBLE) {
      return "MaskedInterruptible";
    }
    if (mask == Abi.MASKED_UNINTERRUPTIBLE) {
      return "MaskedUninterruptible";
    }
    return "mask(" + mask + ")";
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : c.runq) {
          f.runQueueCap = -1;
        }
        c.runq.clear();
      }
    }
  }

  /**
   * Shared thunk body mirroring the fixture's {@code observedThunk}: a prefix counted
   * once, an inner mask region (MI) around a real MVar take park, then a suffix
   * outside the inner mask. The take-continuation (label 1) runs on resume before
   * the restored mask frame exits, so it observes the resumer ambient mask; the
   * after-mask probe (label 2) runs after the restored mask frame exits, so it
   * observes the exit-restore clobber. Label 0 never re-runs (no prefix replay).
   */
  private static final class SharedBody extends Code {
    final MVar gate;
    final Info entry = Info.thunk(this, 0, "mask-resume-shared");
    final Info contA = Info.block(this, 1, Abi.RETURN_POINT, "mask-resume-takecont", 0, 0, 0, 0);
    final Info belowB = Info.block(this, 2, Abi.RETURN_POINT, "mask-resume-aftermask", 0, 0, 0, 0);
    int prefixes;
    int suffixes;
    int initialInner = -1;
    int bodyMask = -1;
    int afterInner = -1;
    Object taken;

    SharedBody(MVar gate) {
      this.gate = gate;
    }

    @Override
    public Info info(int label) {
      if (label == 1) {
        return contA;
      }
      if (label == 2) {
        return belowB;
      }
      return entry;
    }

    @Override
    public int run(int label, Fiber f) {
      if (label == 1) {
        // First run happens on AP_STACK resume, above the restored mask frame:
        // observe the resumer ambient mask, then complete the take against the
        // post-fill gate (the park point re-performs the primop; label 0 does
        // not re-run, so the prefix stays single).
        bodyMask = f.mask;
        f.next = ContinueResume.frame();
        int st = gate.take(f);
        if (st == Abi.BLOCK) {
          return Abi.BLOCK;
        }
        taken = f.r[0];
        f.popR();
        f.r[0] = taken;
        return Abi.RETURN;
      }
      if (label == 2) {
        // Runs after the restored mask frame exits: suffix plus afterInner.
        suffixes++;
        afterInner = f.mask;
        Object v = f.r[0];
        f.popR();
        f.r[0] = v;
        return Abi.RETURN;
      }
      prefixes++;
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(belowB);
      if (!MaskFrame.push(f, f.mask)) {
        return f.reserveFailed();
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      initialInner = f.mask;
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(contA);
      f.next = ContinueResume.frame();
      return gate.take(f);
    }
  }

  /** Handler outside UPDATE: records the delivered payload by identity. */
  private static final class Handler extends Code {
    Info self = Info.block(this, 0, Abi.FUNCTION, "mask-resume-handler", 0, 0, 0, 0);
    boolean ran;
    Object got;

    @Override
    public Info info(int label) {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      got = f.r[0];
      return Abi.DONE;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "mask-resume-enter", 0, 0, 0, 0);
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

  private static void runCase(Mode mode) {
    String tag = mode.label;
    Scheduler s = new Scheduler(1);
    try {
      MVar gate = new MVar();
      SharedBody body = new SharedBody(gate);
      Thunk shared = new Thunk(body.entry);
      Object payload = new Object();

      // Worker: Stop, catch outside UPDATE, then the real Thunk.enter claim.
      Fiber w = s.newFiber(0);
      clearRunq(s);
      w.mask = Abi.UNMASKED;
      Handler handler = new Handler();
      if (!CatchFrame.push(w, handler.self, Abi.UNMASKED)) {
        check(tag + " catch push", false, "reserve failed: " + w.faultMessage());
        return;
      }
      w.r[0] = shared;
      int claimed = shared.enter(w);
      check(tag + " real thunk.enter claims UPDATE", claimed == Abi.CONTINUE,
          "st=" + claimed + " fault=" + w.faultMessage());
      int stPark = Dispatcher.run(w);
      check(tag + " reached MVar park before cancel", stPark == Abi.BLOCK,
          "st=" + stPark + " fault=" + w.faultMessage());
      check(tag + " real MVar park installed", gate.waiters() == 1,
          "waiters=" + gate.waiters());
      check(tag + " interrupted after prefix and before suffix",
          body.prefixes == 1 && body.suffixes == 0,
          "prefix=" + body.prefixes + " suffix=" + body.suffixes);
      check(tag + " initial-inner is MaskedInterruptible",
          body.initialInner == Abi.MASKED_INTERRUPTIBLE,
          "got=" + maskName(body.initialInner));

      // REAL throwTo delivery: enqueue plus the real raise gate (never a
      // hand-set deliveringAsync flag), then run the unwind.
      HsException death = new HsException(HsException.USER, payload);
      w.asyncHarness.throwTo(w, death, "apstack-mask-resume");
      int dl = w.asyncHarness.tryDeliver(w, "apstack-mask-resume-deliver");
      check(tag + " real throwTo delivery raises",
          dl == Abi.RAISE && w.raised == death,
          "dl=" + dl + " raised=" + w.raised);
      AsyncReq last = w.asyncHarness.lastRaised();
      check(tag + " exactly-once claim, pending drained",
          last != null && last.state() == AsyncReq.State.RAISED && w.pendingAsyncCount() == 0,
          "last=" + last + " pending=" + w.pendingAsyncCount());
      int stH = Dispatcher.run(w);
      check(tag + " caught outside UPDATE with payload identity",
          stH == Abi.DONE && handler.ran && handler.got == payload && body.suffixes == 0,
          "st=" + stH + " ran=" + handler.ran + " suffix=" + body.suffixes
              + " fault=" + w.faultMessage());
      check(tag + " interrupt published an ApStack",
          shared.stateAcquire() == Thunk.INDIRECTION && shared.payload() instanceof ApStack,
          "state=" + shared.stateAcquire() + " payload=" + shared.payload());
      if (!(shared.payload() instanceof ApStack)) {
        return;
      }
      ApStack suspension = (ApStack) shared.payload();
      ApStack.FrameSnap maskSnap = null;
      for (ApStack.FrameSnap snap : suspension.frames()) {
        if (snap.info == MaskFrame.frame()) {
          maskSnap = snap;
        }
      }
      check(tag + " suspended ApStack carries the mask snap", maskSnap != null,
          "frames=" + suspension.frames().size());
      check(tag + " mask snap saves ambient Unmasked",
          maskSnap != null && maskSnap.words.length == 1
              && maskSnap.words[0] == Abi.UNMASKED,
          "words=" + (maskSnap == null ? "none" : maskSnap.words.length));

      // Fill the gate (native putMVar gate ()) so the resumed take completes.
      Object gateValue = new Object();
      Fiber p = s.newFiber(0);
      clearRunq(s);
      p.next = ContinueResume.frame();
      p.r[1] = gateValue;
      check(tag + " gate fill", gate.put(p) == Abi.CONTINUE, "put failed");

      // Resume on a fresh fiber under the case's resumer mask. MU uses the
      // resumer's own outer mask frame; the restored chunk must NOT apply its
      // captured masks on entry (body observes the resumer ambient mask), while
      // the captured frame's exit restore clobbers back to Unmasked.
      Fiber g = s.newFiber(0);
      clearRunq(s);
      g.pushInfo(Stop.frame(0, 0));
      if (mode == Mode.MU) {
        if (!MaskFrame.push(g, Abi.UNMASKED)) {
          check(tag + " resumer outer mask push", false, "reserve failed");
          return;
        }
        g.mask = Abi.MASKED_UNINTERRUPTIBLE;
      } else {
        g.mask = Abi.UNMASKED;
      }
      int before = g.mask;
      check(tag + " entered chosen resumer mask", before == mode.resumerMask,
          "got=" + maskName(before));
      g.next = new EnterThunk(shared).entry();
      int stR = Dispatcher.run(g);
      check(tag + " resume completes", stR == Abi.DONE,
          "st=" + stR + " fault=" + g.faultMessage());
      check(tag + " resumed without prefix replay",
          body.prefixes == 1 && body.suffixes == 1,
          "prefix=" + body.prefixes + " suffix=" + body.suffixes);
      check(tag + " resumed take consumed the post-fill value", body.taken == gateValue,
          "taken=" + body.taken);
      check(tag + " body observes resumer mask, not captured MI",
          body.bodyMask == mode.resumerMask,
          "got=" + maskName(body.bodyMask) + " want=" + maskName(mode.resumerMask));
      check(tag + " mask-frame exit restore clobbers to Unmasked",
          body.afterInner == Abi.UNMASKED,
          "got=" + maskName(body.afterInner));
      check(tag + " after is Unmasked", g.mask == Abi.UNMASKED,
          "got=" + maskName(g.mask));
      int outside = g.mask;
      check(tag + " outside is Unmasked", outside == Abi.UNMASKED,
          "got=" + maskName(outside));
      check(tag + " resume delivers shared result",
          g.r[0] == body.taken && shared.payload() == body.taken,
          "r0=" + g.r[0] + " payload=" + shared.payload());

      // Third force shares the result with no replay.
      Fiber h = s.newFiber(0);
      clearRunq(s);
      h.pushInfo(Stop.frame(0, 0));
      h.next = new EnterThunk(shared).entry();
      int st3 = Dispatcher.run(h);
      check(tag + " later force shares result and IO suffix",
          st3 == Abi.DONE && h.r[0] == body.taken
              && body.prefixes == 1 && body.suffixes == 1,
          "st=" + st3 + " r0=" + h.r[0]);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (IllegalStateException ignored) {
        // Never bound; Dispatcher-only path.
      }
    }
  }

  public static void main(String[] args) {
    runCase(Mode.U);
    runCase(Mode.MU);
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("apstack-mask-resume-cases " + passed);
  }
}
