// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Wave 41D {@code iso-w41-04} top-down `Capability`-staged `evalWhnf`
 * window check (PRD §4; INV-STACK-001..005, INV-QUAL-003, INV-QUAL-007).
 *
 * <p>See Note [Top-Down Capability-Staged evalWhnf Window] in
 * {@link Dispatcher}.
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file, plus the `throwTo`/`MVar`/`catch#` permutation
 * suite:
 *
 * <ul>
 *   <li>regression leg: outer-to-inner materialization order
 *       ({@code 0..depth-1}) produces bit-for-bit identical `Fiber` stack
 *       frames as the baseline `Dispatcher` nested-enter sequence on a
 *       {@code depth == 16} bounce, on {@link Fiber#raise}, and on
 *       `MVar` park;</li>
 *   <li>positive (+) leg: valid boundary depths ({@code 0}, {@code 1},
 *       {@code 15}, {@code 16}, {@code 64} deep nested thunk chains, zero
 *       {@code StackOverflowError} per INV-STACK-005), the exact `Fiber`
 *       stack allocation reduction proof on shallow nested thunks
 *       ({@code <= 15}), and the {@code stageThunk[]} zero-retention check
 *       after exit;</li>
 *   <li>negative (-) leg: active {@link DapRuntimeGate} / prompt /
 *       `catch#` / `throwTo` at every depth {@code 0..15} under
 *       `UNMASKED`/`MASKED_INTERRUPTIBLE`/`MASKED_UNINTERRUPTIBLE` plus
 *       `MVar` park mid-window: every refusal fails closed and every
 *       bounce materializes cleanly with 0 corrupted frames, 0 leaked
 *       refs, 0 lost async exceptions.</li>
 * </ul>
 *
 * <p>Mode-agnostic: green with and without
 * {@code -Dghcjvm.lazySpillWindow=true} (disabled mode asserts the
 * fail-closed legacy path) and with and without
 * {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave41SpillWindowCheck {
  private Wave41SpillWindowCheck() {}

  private static int fails;
  private static int passes;

  /** True when this JVM opted into the W41-04 window at process start. */
  private static final boolean W41 = Dispatcher.spillWindowEnabled();

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok w41spill." + name);
      passes++;
    } else {
      System.out.println("FAIL w41spill." + name + ": " + detail);
      fails++;
    }
  }

  private static Fiber freshFiber(int stackLimit) {
    return new Fiber(Abi.DEFAULT_FUEL, stackLimit, false);
  }

  private static Capability freshCap() {
    return new Capability(0);
  }

  /** Never-entered body: staging tests never run thunk bodies. */
  private static final class NopBody extends Code {
    private final Info self = Info.thunk(this, 0, "w41spill-nop");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w41spill-nop entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk freshThunk(String name) {
    return Thunk.of0(Info.thunk(new NopBody(), 0, name));
  }

  private static Thunk[] chain(int n) {
    Thunk[] ts = new Thunk[n];
    for (int i = 0; i < n; i++) {
      ts[i] = freshThunk("w41spill-t" + i);
    }
    return ts;
  }

  /** Enter-thunk driver block (same shape as the other RTS check harnesses). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w41spill-enter", 0, 0, 0, 0);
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

  /** Raising body for the synchronous-unwind regression. */
  private static final class RaiseBody extends Code {
    private final Info self = Info.thunk(this, 0, "w41spill-raise");
    private final Object payload;

    RaiseBody(Object payload) {
      this.payload = payload;
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raiseUser(payload);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Catch# probe handler: records the delivered payload, then DONE. */
  private static final class CatchProbe extends Code {
    private final Info self =
        Info.block(this, 0, Abi.FUNCTION, "w41spill-catch", 0, 1, 0, 0);
    Object caught;
    int runs;

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      caught = f.r[0];
      runs++;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Bottom terminator + catch# below the update under test. `Stop` must be
   * pushed FIRST (stack bottom): pushing it above the update frame would
   * route the synchronous unwind into `Stop` instead of the handler.
   */
  private static boolean installStopAndCatch(Fiber f, CatchProbe probe) {
    if (!f.reserve(0, 1)) {
      return false;
    }
    f.pushInfo(Stop.frame(0, 1));
    return CatchFrame.push(f, probe.entry(), Abi.UNMASKED);
  }

  private static int runEnter(Fiber f, Thunk t) {
    f.next = new EnterThunk(t).entry();
    return Dispatcher.run(f);
  }

  /** Live `rs[]` prefix snapshot (spill-free tests only: committedR == 0). */
  private static Object[] snap(Fiber f) {
    return Arrays.copyOf(f.rs, f.rsp);
  }

  private static boolean stagedIsClear(Capability cap) {
    for (int i = 0; i < Dispatcher.SPILL_WINDOW_MAX; i++) {
      if (cap.stageThunk[i] != null || cap.stageInfo[i] != null) {
        return false;
      }
    }
    return true;
  }

  private static String orderDetail(Fiber f) {
    StringBuilder sb = new StringBuilder("[");
    for (int i = 0; i < f.rsp; i++) {
      if (i > 0) {
        sb.append(',');
      }
      Object o = f.rs[i];
      sb.append(o == ThunkUpdate.frame() ? "U" : o == null ? "null" : "T");
    }
    return sb.append(']').toString();
  }

  // ------------------------------------------------------------------
  // regression leg: outer-to-inner order == baseline nested-enter order.
  // ------------------------------------------------------------------

  private static void regressionOrder16Leg() {
    Thunk[] ts = chain(16);
    // Baseline: the canonical nested-enter push sequence.
    Fiber base = freshFiber(2048);
    int baseRsp0 = base.rsp;
    if (!base.reserve(0, 32)) {
      check("regression.order16.base-reserve", false, base.faultMessage());
      return;
    }
    for (int i = 0; i < 16; i++) {
      base.pushR(ts[i]);
      base.pushInfo(ThunkUpdate.frame());
    }
    Object[] want = snap(base);
    if (W41) {
      Fiber f = freshFiber(2048);
      Capability cap = freshCap();
      for (int i = 0; i < 16; i++) {
        if (!Dispatcher.spillTryStage(f, cap, ts[i], null, i)) {
          check("regression.order16.stage" + i, false, "refused at level " + i);
          return;
        }
      }
      Object bounced = Dispatcher.spillBounce(f, cap, 16);
      check("regression.order16.bounce", bounced == Dispatcher.BOUNCE_SENTINEL,
          "got " + bounced);
      check("regression.order16.frames",
          Arrays.equals(snap(f), want),
          "window=" + orderDetail(f));
      check("regression.order16.rsp", f.rsp == 32 && base.rsp - baseRsp0 == 32,
          "f.rsp=" + f.rsp + " base=" + (base.rsp - baseRsp0));
      check("regression.order16.clear", stagedIsClear(cap), "staging retained");
    } else {
      // Disabled kill switch: fail closed to the legacy path.
      Fiber f = freshFiber(2048);
      Capability cap = freshCap();
      check("regression.order16.disabled-refuses",
          !Dispatcher.spillWindowEligible(f)
              && !Dispatcher.spillTryStage(f, cap, ts[0], null, 0),
          "window engaged while disabled");
      check("regression.order16.disabled-baseline",
          Arrays.equals(snap(base), want), "baseline unstable");
    }
  }

  private static void regressionRaiseLeg() {
    Object payload = new Object();
    // Window fiber: catch below, one staged raising thunk, bounce, drive.
    // Baseline fiber: identical shape via the canonical manual push.
    int[] statuses = new int[2];
    Object[] caught = new Object[2];
    int[] states = new int[2];
    int[] rsps = new int[2];
    for (int side = 0; side < 2; side++) {
      Fiber f = freshFiber(2048);
      CatchProbe probe = new CatchProbe();
      if (!installStopAndCatch(f, probe)) {
        check("regression.raise.catch" + side, false, f.faultMessage());
        return;
      }
      Thunk t = Thunk.of0(new RaiseBody(payload).entry());
      boolean windowed = W41 && side == 0;
      if (windowed) {
        Capability cap = freshCap();
        if (!Dispatcher.spillTryStage(f, cap, t, null, 0)) {
          check("regression.raise.stage", false, "refused");
          return;
        }
        Object bounced = Dispatcher.spillBounce(f, cap, 1);
        if (bounced != Dispatcher.BOUNCE_SENTINEL) {
          check("regression.raise.bounce", false, "got " + bounced);
          return;
        }
        if (!stagedIsClear(cap)) {
          check("regression.raise.clear", false, "staging retained");
          return;
        }
      } else {
        if (!f.reserve(0, 2)) {
          check("regression.raise.reserve" + side, false, f.faultMessage());
          return;
        }
        f.pushR(t);
        f.pushInfo(ThunkUpdate.frame());
      }
      statuses[side] = runEnter(f, t);
      caught[side] = probe.caught;
      states[side] = t.stateAcquire();
      rsps[side] = f.rsp;
      if (probe.runs != 1) {
        check("regression.raise.handler" + side, false, "runs=" + probe.runs);
        return;
      }
    }
    check("regression.raise.status",
        statuses[0] == Abi.DONE && statuses[1] == Abi.DONE,
        "st=" + statuses[0] + "/" + statuses[1]);
    check("regression.raise.payload", caught[0] == payload && caught[1] == payload,
        "caught=" + caught[0] + "/" + caught[1]);
    // No stranded BLACKHOLE (C-06): the sync unwind publishes the
    // RaiseClosure over an INDIRECTION on both paths.
    check("regression.raise.no-stranded-blackhole",
        states[0] == Thunk.INDIRECTION && states[1] == Thunk.INDIRECTION,
        "states=" + states[0] + "/" + states[1]);
    check("regression.raise.parity", rsps[0] == rsps[1],
        "rsps=" + rsps[0] + "/" + rsps[1]);
  }

  private static void regressionMvarParkLeg() {
    Thunk[] ts = chain(5);
    Fiber f = freshFiber(2048);
    Capability cap = freshCap();
    if (W41) {
      for (int i = 0; i < 5; i++) {
        if (!Dispatcher.spillTryStage(f, cap, ts[i], null, i)) {
          check("regression.mvar.stage" + i, false, "refused");
          return;
        }
      }
      Object bounced = Dispatcher.spillBounce(f, cap, 5);
      if (bounced != Dispatcher.BOUNCE_SENTINEL) {
        check("regression.mvar.bounce", false, "got " + bounced);
        return;
      }
    } else {
      if (!f.reserve(0, 10)) {
        check("regression.mvar.reserve", false, f.faultMessage());
        return;
      }
      for (int i = 0; i < 5; i++) {
        f.pushR(ts[i]);
        f.pushInfo(ThunkUpdate.frame());
      }
    }
    f.next = ContinueResume.frame();
    MVar m = new MVar();
    int st = m.take(f);
    check("regression.mvar.blocks", st == Abi.BLOCK && f.state == FiberState.BLOCKED,
        "st=" + st + " state=" + f.state);
    boolean orderOk = f.rsp == 10;
    for (int i = 0; orderOk && i < 5; i++) {
      orderOk = f.rs[2 * i] == ts[i] && f.rs[2 * i + 1] == ThunkUpdate.frame();
    }
    check("regression.mvar.frames-intact", orderOk, orderDetail(f));
    check("regression.mvar.clear", stagedIsClear(cap), "staging retained");
    // NEVER mutate Fiber after park (WE-1): post-park calls fail closed.
    Object[] before = snap(f);
    check("regression.mvar.post-park-refuses",
        !Dispatcher.spillTryStage(f, cap, ts[0], null, 0)
            && !Dispatcher.spillWindowEligible(f),
        "window engaged after park");
    Dispatcher.spillBounce(f, cap, 0);
    check("regression.mvar.post-park-no-mutate", Arrays.equals(snap(f), before),
        orderDetail(f));
  }

  // ------------------------------------------------------------------
  // positive (+) leg: boundary depths, allocation proof, zero retention.
  // ------------------------------------------------------------------

  private static void positiveBoundaryLeg() {
    int[] depths = {0, 1, 15, 16, 64};
    for (int n : depths) {
      Fiber f = freshFiber(2048);
      Capability cap = freshCap();
      Thunk[] ts = chain(n);
      int rsp0 = f.rsp;
      Object out;
      try {
        out = Dispatcher.spillDrainChain(f, cap, ts, n);
      } catch (StackOverflowError soe) {
        check("positive.boundary" + n + ".no-stack-overflow", false, "threw");
        return;
      }
      if (!W41) {
        // Disabled kill switch: the legacy path owns deep chains, so the
        // driver refuses at the first level with zero frames pushed (the
        // empty chain is a vacuous no-op in both modes).
        Object wantOut = n == 0 ? null : Dispatcher.BOUNCE_SENTINEL;
        check("positive.boundary" + n + ".disabled-closed",
            out == wantOut && f.rsp == rsp0 && stagedIsClear(cap),
            "out=" + out + " rsp=" + f.rsp);
        continue;
      }
      if (n <= 16) {
        // Fully staged, window still open: commit (n < 16) or bounce
        // (n == 16) with frames in exact outer-to-inner order.
        check("positive.boundary" + n + ".staged", out == null,
            "out=" + out);
        if (out != null) {
          continue;
        }
        Object[] staged = Arrays.copyOf(cap.stageThunk, n);
        boolean stagedOk = true;
        for (int i = 0; i < n; i++) {
          stagedOk &= staged[i] == ts[i];
        }
        check("positive.boundary" + n + ".top-down", stagedOk, "mis-staged");
        if (n < 16) {
          Dispatcher.spillCommit(cap, n, null);
          check("positive.boundary" + n + ".zero-frames",
              f.rsp == rsp0 && stagedIsClear(cap),
              "rsp=" + f.rsp + " want=" + rsp0);
        } else {
          Object bounced = Dispatcher.spillBounce(f, cap, n);
          boolean orderOk = bounced == Dispatcher.BOUNCE_SENTINEL
              && f.rsp - rsp0 == 2 * n;
          for (int i = 0; orderOk && i < n; i++) {
            orderOk = f.rs[rsp0 + 2 * i] == ts[i]
                && f.rs[rsp0 + 2 * i + 1] == ThunkUpdate.frame();
          }
          check("positive.boundary" + n + ".bounce16", orderOk,
              "out=" + bounced + " rsp=" + f.rsp);
          check("positive.boundary" + n + ".clear", stagedIsClear(cap),
              "staging retained");
        }
      } else {
        check("positive.boundary" + n + ".bounced", out == Dispatcher.BOUNCE_SENTINEL,
            "out=" + out);
        boolean orderOk = f.rsp - rsp0 == 2 * n;
        for (int i = 0; orderOk && i < n; i++) {
          orderOk = f.rs[rsp0 + 2 * i] == ts[i]
              && f.rs[rsp0 + 2 * i + 1] == ThunkUpdate.frame();
        }
        check("positive.boundary" + n + ".frames", orderOk,
            "rsp=" + f.rsp + " want=" + (rsp0 + 2 * n));
        check("positive.boundary" + n + ".clear", stagedIsClear(cap),
            "staging retained");
      }
    }
  }

  private static void positiveAllocReductionLeg() {
    Thunk[] ts = chain(15);
    Fiber base = freshFiber(2048);
    int base0 = base.stackDepthRefs();
    if (!base.reserve(0, 30)) {
      check("positive.alloc.base-reserve", false, base.faultMessage());
      return;
    }
    for (int i = 0; i < 15; i++) {
      base.pushR(ts[i]);
      base.pushInfo(ThunkUpdate.frame());
    }
    int baseDelta = base.stackDepthRefs() - base0;
    if (!W41) {
      check("positive.alloc.disabled-baseline", baseDelta == 30,
          "delta=" + baseDelta);
      return;
    }
    Fiber f = freshFiber(2048);
    Capability cap = freshCap();
    int rsp0 = f.stackDepthRefs();
    boolean ok = true;
    for (int i = 0; i < 15; i++) {
      ok &= Dispatcher.spillTryStage(f, cap, ts[i], null, i);
    }
    check("positive.alloc.staged", ok, "refused");
    Dispatcher.spillCommit(cap, 15, null);
    int winDelta = f.stackDepthRefs() - rsp0;
    check("positive.alloc.reduction",
        baseDelta == 30 && winDelta == 0, "base=" + baseDelta + " win=" + winDelta);
    check("positive.alloc.clear", stagedIsClear(cap), "staging retained");
  }

  private static void positiveZeroRetentionLeg() {
    if (!W41) {
      check("positive.retention.disabled", true, "");
      return;
    }
    // Exit via commit.
    Capability c1 = freshCap();
    Fiber f1 = freshFiber(64);
    for (int i = 0; i < 5; i++) {
      Dispatcher.spillTryStage(f1, c1, freshThunk("r" + i), null, i);
    }
    Dispatcher.spillCommit(c1, 5, null);
    check("positive.retention.commit", stagedIsClear(c1), "retained");
    // Exit via bounce.
    Capability c2 = freshCap();
    Fiber f2 = freshFiber(2048);
    Thunk[] ts = chain(9);
    for (int i = 0; i < 9; i++) {
      Dispatcher.spillTryStage(f2, c2, ts[i], null, i);
    }
    Dispatcher.spillBounce(f2, c2, 9);
    check("positive.retention.bounce", stagedIsClear(c2), "retained");
    // Exit via reserve failure: STACK_OVERFLOW raised, still zero retention.
    Capability c3 = freshCap();
    Fiber f3 = freshFiber(4);
    Thunk[] big = chain(16);
    for (int i = 0; i < 16; i++) {
      if (!Dispatcher.spillTryStage(f3, c3, big[i], null, i)) {
        check("positive.retention.stage" + i, false, "refused");
        return;
      }
    }
    Object out = Dispatcher.spillBounce(f3, c3, 16);
    check("positive.retention.overflow-raises",
        out == f3.raised && f3.raised != null
            && HsException.STACK_OVERFLOW.equals(f3.raised.tag()),
        "out=" + out);
    check("positive.retention.overflow-clear", stagedIsClear(c3), "retained");
  }

  // ------------------------------------------------------------------
  // negative (-) leg: guards, masks, throwTo storm, catch, MVar park.
  // ------------------------------------------------------------------

  private static void negativeGuardsLeg() {
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int mask : masks) {
      for (int d = 0; d < 16; d++) {
        Fiber f = freshFiber(2048);
        Capability cap = freshCap();
        f.mask = mask;
        boolean staged = true;
        Thunk[] ts = chain(d);
        for (int i = 0; i < d; i++) {
          boolean one = W41 && Dispatcher.spillTryStage(f, cap, ts[i], null, i);
          if (W41 && !one) {
            check("negative.guards.stage" + mask + "." + d, false, "refused at " + i);
            return;
          }
          if (!W41 && one) {
            check("negative.guards.disabled" + mask + "." + d, false, "engaged at " + i);
            return;
          }
          staged &= one;
        }
        if (W41 && d > 0 && !staged) {
          check("negative.guards.stage" + mask + "." + d, false, "refused");
          return;
        }
        // Active DAP fails closed at every depth.
        DapRuntimeGate.setArmed(true);
        boolean dapRefused;
        try {
          dapRefused = !Dispatcher.spillTryStage(f, cap, freshThunk("dap"), null, d % 16)
              && !Dispatcher.spillWindowEligible(f);
        } finally {
          DapRuntimeGate.setArmed(false);
        }
        if (W41 && !dapRefused) {
          check("negative.guards.dap" + mask + "." + d, false, "engaged under DAP");
          return;
        }
        // Active SP_NO_PROMPTS fails closed at every depth.
        RtsSwitchPoints.invalidateNoPrompts();
        boolean promptRefused;
        try {
          promptRefused = !Dispatcher.spillTryStage(f, cap, freshThunk("prm"), null, d % 16)
              && !Dispatcher.spillWindowEligible(f);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
        if (W41 && !promptRefused) {
          check("negative.guards.prompt" + mask + "." + d, false, "engaged with prompts");
          return;
        }
        // Pending async (throwTo planted via the poll-flag harness) fails
        // closed at every depth; the bounce preserves the pending flag
        // (0 lost async exceptions) with frames in exact order.
        f.pollFlags = Fiber.POLL_QUEUED_BIT;
        boolean pollRefused = !Dispatcher.spillTryStage(f, cap, freshThunk("pol"), null, d % 16);
        if (W41 && !pollRefused) {
          check("negative.guards.poll" + mask + "." + d, false, "staged over pending async");
          return;
        }
        // Disabled mode never staged: only a vacuous bounce is well-formed
        // (materializing unstaged slots would fault by design).
        Object bounced = W41
            ? Dispatcher.spillBounce(f, cap, d)
            : Dispatcher.spillBounce(f, cap, 0);
        if (!W41) {
          if (bounced != Dispatcher.BOUNCE_SENTINEL || f.rsp != 0 || !stagedIsClear(cap)) {
            check("negative.guards.disabled-clean" + mask + "." + d, false,
                "mutated while disabled");
            return;
          }
        }
        if (W41) {
          if (bounced != Dispatcher.BOUNCE_SENTINEL) {
            check("negative.guards.bounce" + mask + "." + d, false, "got " + bounced);
            return;
          }
          boolean orderOk = f.rsp == 2 * d;
          for (int i = 0; orderOk && i < d; i++) {
            orderOk = f.rs[2 * i] == ts[i] && f.rs[2 * i + 1] == ThunkUpdate.frame();
          }
          if (!orderOk || !stagedIsClear(cap) || f.pollFlags == 0) {
            check("negative.guards.clean" + mask + "." + d, false,
                "order=" + orderOk + " poll=" + f.pollFlags);
            return;
          }
          f.refreshPollFlags();
        }
      }
    }
    check("negative.guards.all",
        !DapRuntimeGate.isArmedFast() && RtsSwitchPoints.isNoPrompts(),
        "gate left armed");
  }

  private static void negativeMalformedLeg() {
    Fiber f = freshFiber(64);
    Capability cap = freshCap();
    int rsp0 = f.rsp;
    Thunk t = freshThunk("malformed");
    check("negative.malformed.depth-neg", !Dispatcher.spillTryStage(f, cap, t, null, -1), "staged");
    check("negative.malformed.depth16", !Dispatcher.spillTryStage(f, cap, t, null, 16), "staged");
    check("negative.malformed.depth100", !Dispatcher.spillTryStage(f, cap, t, null, 100), "staged");
    check("negative.malformed.null-thunk", !Dispatcher.spillTryStage(f, cap, null, null, 0), "staged");
    check("negative.malformed.null-fiber", !Dispatcher.spillTryStage(null, cap, t, null, 0), "staged");
    check("negative.malformed.null-cap", !Dispatcher.spillTryStage(f, null, t, null, 0), "staged");
    check("negative.malformed.null-drain", Dispatcher.spillDrainChain(null, cap, null, 0) == null, "drained");
    if (W41) {
      long fuel = f.fuel;
      f.fuel = 0;
      try {
        check("negative.malformed.fuel-refuses", !Dispatcher.spillTryStage(f, cap, t, null, 0), "staged");
      } finally {
        f.fuel = fuel;
      }
    }
    Dispatcher.spillClear(null, 16);
    Dispatcher.spillClear(cap, -5);
    check("negative.malformed.clear-safe", stagedIsClear(cap), "retained");
    check("negative.malformed.unmutated",
        f.rsp == rsp0 && stagedIsClear(cap), "mutated rsp=" + f.rsp);
    if (!W41) {
      check("negative.malformed.disabled-vacuous",
          Dispatcher.spillBounce(f, cap, 0) == Dispatcher.BOUNCE_SENTINEL,
          "bounce failed while disabled");
    }
  }

  private static void negativeCatchPermutationLeg() {
    // Framewalk parity (C-07): with catch# below, a mid-window bounce
    // leaves exactly the baseline frame list for continuation capture.
    {
      Fiber f = freshFiber(2048);
      CatchProbe probe = new CatchProbe();
      if (!CatchFrame.push(f, probe.entry(), Abi.UNMASKED)) {
        check("negative.catch.push", false, f.faultMessage());
        return;
      }
      Thunk[] ts = chain(4);
      if (W41) {
        Capability cap = freshCap();
        for (int i = 0; i < 4; i++) {
          if (!Dispatcher.spillTryStage(f, cap, ts[i], null, i)) {
            check("negative.catch.stage", false, "refused at " + i);
            return;
          }
        }
        Object bounced = Dispatcher.spillBounce(f, cap, 4);
        if (bounced != Dispatcher.BOUNCE_SENTINEL || !stagedIsClear(cap)) {
          check("negative.catch.bounce", false, "got " + bounced);
          return;
        }
      } else {
        if (!f.reserve(0, 8)) {
          check("negative.catch.reserve", false, f.faultMessage());
          return;
        }
        for (int i = 0; i < 4; i++) {
          f.pushR(ts[i]);
          f.pushInfo(ThunkUpdate.frame());
        }
      }
      boolean layoutOk = f.rs[1] == CatchFrame.frame();
      for (int i = 0; layoutOk && i < 4; i++) {
        layoutOk = f.rs[2 + 2 * i] == ts[i]
            && f.rs[2 + 2 * i + 1] == ThunkUpdate.frame();
      }
      check("negative.catch.layout", layoutOk, orderDetail(f));
    }
    // Delivery parity: a bounced single raising update above catch#
    // delivers the payload under every mask with no stranded blackhole.
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int mask : masks) {
      Fiber f = freshFiber(2048);
      CatchProbe probe = new CatchProbe();
      if (!installStopAndCatch(f, probe)) {
        check("negative.catch.push" + mask, false, f.faultMessage());
        return;
      }
      Capability cap = freshCap();
      Object payload = new Object();
      Thunk raising = Thunk.of0(new RaiseBody(payload).entry());
      if (W41) {
        if (!Dispatcher.spillTryStage(f, cap, raising, null, 0)) {
          check("negative.catch.stage" + mask, false, "refused");
          return;
        }
        Object bounced = Dispatcher.spillBounce(f, cap, 1);
        if (bounced != Dispatcher.BOUNCE_SENTINEL || !stagedIsClear(cap)) {
          check("negative.catch.bounce" + mask, false, "got " + bounced);
          return;
        }
      } else {
        if (!f.reserve(0, 2)) {
          check("negative.catch.reserve" + mask, false, f.faultMessage());
          return;
        }
        f.pushR(raising);
        f.pushInfo(ThunkUpdate.frame());
      }
      f.mask = mask;
      int st = runEnter(f, raising);
      if (st != Abi.DONE || probe.runs != 1 || probe.caught != payload) {
        check("negative.catch.delivery" + mask, false,
            "st=" + st + " runs=" + probe.runs + " fault=" + f.faultMessage()
                + " raised=" + f.raised);
        return;
      }
      if (raising.stateAcquire() == Thunk.BLACKHOLE) {
        check("negative.catch.stranded" + mask, false, "BLACKHOLE stranded");
        return;
      }
    }
    check("negative.catch.all", true, "");
  }

  private static void negativeMvarParkMidWindowLeg() {
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE};
    for (int mask : masks) {
      Fiber f = freshFiber(2048);
      Capability cap = freshCap();
      f.mask = mask;
      Thunk[] ts = chain(6);
      if (W41) {
        for (int i = 0; i < 6; i++) {
          if (!Dispatcher.spillTryStage(f, cap, ts[i], null, i)) {
            check("negative.mvarpark.stage" + mask, false, "refused at " + i);
            return;
          }
        }
        Object bounced = Dispatcher.spillBounce(f, cap, 6);
        if (bounced != Dispatcher.BOUNCE_SENTINEL) {
          check("negative.mvarpark.bounce" + mask, false, "got " + bounced);
          return;
        }
      } else {
        if (!f.reserve(0, 12)) {
          check("negative.mvarpark.reserve" + mask, false, f.faultMessage());
          return;
        }
        for (int i = 0; i < 6; i++) {
          f.pushR(ts[i]);
          f.pushInfo(ThunkUpdate.frame());
        }
      }
      f.next = ContinueResume.frame();
      MVar m = new MVar();
      int st = m.take(f);
      if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
        check("negative.mvarpark.blocks" + mask, false, "st=" + st);
        return;
      }
      boolean orderOk = f.rsp == 12;
      for (int i = 0; orderOk && i < 6; i++) {
        orderOk = f.rs[2 * i] == ts[i] && f.rs[2 * i + 1] == ThunkUpdate.frame();
      }
      if (!orderOk || !stagedIsClear(cap)) {
        check("negative.mvarpark.clean" + mask, false, orderDetail(f));
        return;
      }
    }
    check("negative.mvarpark.all", true, "");
  }

  public static void main(String[] args) {
    // Regression leg: bit-for-bit baseline parity.
    regressionOrder16Leg();
    regressionRaiseLeg();
    regressionMvarParkLeg();
    // Positive (+) leg: boundaries, allocation proof, zero retention.
    positiveBoundaryLeg();
    positiveAllocReductionLeg();
    positiveZeroRetentionLeg();
    // Negative (-) leg: guards, malformed refusals, catch#/MVar parity.
    negativeGuardsLeg();
    negativeMalformedLeg();
    negativeCatchPermutationLeg();
    negativeMvarParkMidWindowLeg();
    if (fails != 0) {
      System.err.println("spill-window: " + fails + " failure(s)");
      System.exit(1);
    }
    System.out.println("spill-window cases passed: " + passes + " (window "
        + (W41 ? "enabled" : "disabled") + ")");
  }
}
