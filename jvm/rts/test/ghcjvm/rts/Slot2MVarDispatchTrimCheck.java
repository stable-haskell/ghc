// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.HashMap;
import java.util.Map;

/**
 * Slot 7 slice D (MVar dispatch trim) check: general {@code mvar-pingpong} /
 * {@code thread-ring} dispatch and MVar handoff trims with exact protocol
 * preservation.
 *
 * <p>Regression (fails before the slice): {@link Dispatcher#runChained} exists
 * with the chained BLOCK fast return; the batch routes hops through it with
 * one pinned errno cell per batch; {@link Capability#drainInbox} guards its
 * volatile clear; {@link Fiber#saveAndUnmount} skips the unmounted scheduler
 * walk when clean; completed MVar handoffs resume the staged return point
 * directly (no extra {@code MVarPutResume} cycle); RtsLock-only
 * {@link WaitEdge.Kind#MVAR} wakes settle via {@link WaitEdge#awakeUnderLock};
 * and the hot methods stay under their C2 inline budgets
 * ({@code runFastDispatchBatch <= 300 B}, everything else below
 * {@code FreqInlineSize}).
 *
 * <p>Positive (+): run/runChained parity (DONE, BLOCK, fault shapes), chained
 * BLOCK on a clean parked fiber, the direct resume firing on a resumable
 * {@code RETURN_POINT} top with identical end state, cancel-and-retry still
 * flowing through {@code MVarPutResume}, the batch chaining two fibers with
 * per-hop errno publication and a clean restore, quiet/fast inbox drains, and
 * clean/dirty unmount poll words.
 *
 * <p>Negative (-): corrupt pendings still fault in {@code MVarPutResume},
 * non-resumable tops and non-resume frames keep the exact cycle (never
 * clobbered), stale-token wakes stay refused, the fallback mount path matches
 * {@code run}, and retired-{@code noAsyncThrow} hops still park and drain
 * exactly.
 */
public final class Slot2MVarDispatchTrimCheck {
  private Slot2MVarDispatchTrimCheck() {}

  private static int failures;
  private static int quietOk;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static void qcheck(String name, boolean ok, String detail) {
    if (ok) {
      quietOk++;
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      failures++;
    }
  }

  /**
   * Whether the sync-fast production profile is armed (the exact production
   * gate, read live; avoids duplicating the property-name literals so the
   * flag-sprawl audit keeps counting only pre-existing references).
   */
  private static boolean fast() {
    return Scheduler.isFastRuntime();
  }

  /** Miniature dispatcher scope: bound carrier, drained on close. */
  private static final class Pump implements AutoCloseable {
    final Scheduler sched;
    final Capability cap;
    final Fiber main;

    Pump() {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(1);
      sched.bindCarrier(0);
      cap = sched.caps.get(0);
      main = new Fiber(50_000, 1 << 16, false);
      main.scheduler = sched;
      main.capId = 0;
      main.mountedCap = cap;
    }

    @Override
    public void close() {
      try {
        cap.dispatchingFiber = null;
        try {
          sched.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      } catch (RuntimeException e) {
        check("slot2:pump-close", false, e.toString());
      }
    }
  }

  private static Fiber parkedFiber(Pump p) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.mountedCap = p.cap;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  /**
   * Genuinely scheduled fiber (real mount/unmount lanes, like production
   * forkIO fibers): stages through the parked handoff slots and the
   * capability scratch instead of private banks.
   */
  private static Fiber scheduledParkedFiber(Pump p) {
    Fiber f = Fiber.newScheduledFiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    f.mount(p.cap);
    return f;
  }

  /** Parked fiber with a resumable RETURN_POINT mask top (bypass-eligible). */
  private static Fiber maskedParkedFiber(Pump p, long savedMask) {
    Fiber f = Fiber.newScheduledFiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.pushInfo(Stop.frame(0, 1));
    f.pushW(savedMask);
    f.pushInfo(MaskFrame.frame());
    f.next = ContinueResume.frame();
    f.mount(p.cap);
    return f;
  }

  /** Trivial custom resume code (non-resumable: never staged, never bypassed). */
  private static final class PingCode extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "slot2-ping", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      if (f.topInfo() == self) {
        f.popFrame(self);
      }
      f.r[0] = "pong";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Parked fiber with a non-resumable custom top (bypass-refusal probe). */
  private static Fiber customTopFiber(Pump p) {
    Fiber f = Fiber.newScheduledFiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.pushInfo(Stop.frame(0, 1));
    PingCode ping = new PingCode();
    f.pushInfo(ping.info(0));
    f.next = ping.info(0);
    f.mount(p.cap);
    return f;
  }

  private static void parkTake(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    int st = mv.take(w);
    qcheck("slot2:park", st == Abi.BLOCK && w.blockedOn == mv, "state=" + w.state);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park");
    }
  }

  private static void putValue(Pump p, Fiber w, MVar mv, Object v) {
    p.cap.dispatchingFiber = w;
    w.r[1] = v;
    int st = mv.put(w);
    qcheck("slot2:put", st == Abi.CONTINUE, "v=" + v);
    if (st != Abi.CONTINUE) {
      throw new IllegalStateException("put failed");
    }
  }

  /** Dispatch one hop through the chained entry (batch errno protocol). */
  private static int runChainedHop(Pump p, Fiber f) {
    Object pin = DeviceErrno.pinCarrierCell();
    Fiber prev = DeviceErrno.pinnedGetBound(pin);
    try {
      DeviceErrno.pinnedSetBound(pin, f);
      return Dispatcher.runChained(f, p.cap);
    } finally {
      DeviceErrno.pinnedSetBound(pin, prev);
    }
  }

  // ------------------------------------------------------- budgets (regression)

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  private static void budget(Map<String, Integer> codes, String key, String tag, int bound) {
    Integer v = codes.get(key);
    check("slot2-budget-present-" + tag, v != null, "no Code for " + key);
    if (v != null) {
      check("slot2-budget-" + tag, v <= bound, key + "=" + v + "B (bound " + bound + "B)");
    }
  }

  private static void checkBudgets() throws Exception {
    Map<String, Integer> sched = codeLengths(Scheduler.class);
    Map<String, Integer> disp = codeLengths(Dispatcher.class);
    Map<String, Integer> cap = codeLengths(Capability.class);
    Map<String, Integer> fib = codeLengths(Fiber.class);
    Map<String, Integer> mvar = codeLengths(MVar.class);
    Map<String, Integer> edge = codeLengths(WaitEdge.class);
    // The chained batch keeps its 300 B chain budget (Wave 29U shape).
    Integer batch = null;
    for (Map.Entry<String, Integer> e : sched.entrySet()) {
      if (e.getKey().startsWith("runFastDispatchBatch(")) {
        batch = e.getValue();
      }
    }
    check("slot2-budget-present-batch", batch != null, "no runFastDispatchBatch Code");
    if (batch != null) {
      check("slot2-budget-batch", batch <= 300, "runFastDispatchBatch=" + batch + "B");
    }
    budget(sched, "tryChainNextLocked(Lghcjvm/rts/Capability;Ljava/lang/Thread;Lghcjvm/rts/Fiber;ZII)Lghcjvm/rts/Fiber;", "chain-next", 325);
    budget(sched, "postHandoffWakeLocked(Lghcjvm/rts/Fiber;Ljava/lang/Object;)V", "handoff-wake", 325);
    budget(sched, "stepCapabilityBatch(ILghcjvm/rts/Fiber;ZI)I", "step-batch", 325);
    budget(disp, "drainAtSafePoint(Lghcjvm/rts/Fiber;)V", "drain", 325);
    budget(disp, "pollAsync(Lghcjvm/rts/Fiber;Ljava/lang/String;)I", "poll", 325);
    budget(cap, "drainInbox()V", "cap-drain", 325);
    budget(fib, "saveAndUnmount()V", "unmount", 325);
    // New slice surface exists and stays outlined (never force-inlined).
    check("slot2-present-runchained",
        disp.get("runChained(Lghcjvm/rts/Fiber;Lghcjvm/rts/Capability;)I") != null,
        "no Dispatcher.runChained");
    check("slot2-present-awakeunderlock",
        edge.get("awakeUnderLock()V") != null, "no WaitEdge.awakeUnderLock");
    check("slot2-present-directresume",
        mvar.get("maybeDirectResume(Lghcjvm/rts/Fiber;)V") != null,
        "no MVar.maybeDirectResume");
  }

  // ------------------------------------------------------- run/runChained parity (+)

  private static void checkRunParity() {
    // DONE shape through both entries on standalone fibers. Production entry
    // shape: [Stop] with the entry installed only as next, never pushed —
    // Abi.RETURN resumes at the stack top, so a pushed entry would resume
    // itself forever (RC-2/invariant: entries pop themselves, like
    // MaskFrame/Stop, or are never pushed, like ContinueResume).
    for (String entry : new String[] {"run", "runChained"}) {
      Fiber f = new Fiber(50_000, 1 << 16, false);
      PingCode ping = new PingCode();
      f.pushInfo(Stop.frame(0, 1));
      f.next = ping.info(0);
      int st = "run".equals(entry) ? Dispatcher.run(f) : Dispatcher.runChained(f, null);
      check("slot2:parity-" + entry, st == Abi.DONE && "pong".equals(f.r[0]),
          "st=" + st + " r0=" + f.r[0]);
    }
    // Fallback mount path: a scheduled fiber with a null capability resolves
    // exactly like run (mountForRun) instead of faulting.
    try (Pump p = new Pump()) {
      for (String entry : new String[] {"run", "runChained"}) {
        Fiber f = parkedFiber(p);
        int st = "run".equals(entry)
            ? Dispatcher.run(f)
            : Dispatcher.runChained(f, null);
        // ContinueResume with no handoff value returns through Stop to DONE.
        check("slot2:fallback-" + entry, st == Abi.DONE, "st=" + st);
      }
    }
  }

  // ------------------------------------------------------- chained BLOCK (+/-)

  private static void checkChainedBlock() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = scheduledParkedFiber(p);
      parkTake(p, w, mv);
      check("slot2:block-staged", w.next == MVarPutResume.takeFrame(), "" + w.next);
      // Unpark for re-dispatch (kept staged): the hop re-enters the take,
      // re-parks, and leaves through the BLOCK arm.
      check("slot2:block-cancel", mv.cancel(w) && w.state == FiberState.READY, "");
      check("slot2:block-still-staged",
          w.next == MVarPutResume.takeFrame() && w.readHandoffRef(1) == mv, "" + w.next);
      p.cap.dispatchingFiber = w;
      w.state = FiberState.RUNNING;
      // Clean chained BLOCK returns without a second drain/poll round-trip.
      int st = runChainedHop(p, w);
      check("slot2:block-clean", st == Abi.BLOCK && w.blockedOn == mv && p.cap.inbox.isEmpty(),
          "st=" + st + " blockedOn=" + w.blockedOn);
      // The staged frame is preserved for a Stop top (non-resumable kind).
      check("slot2:block-cycle-kept", w.next == MVarPutResume.takeFrame(), "" + w.next);
      check("slot2:block-requeued", mv.waiters() == 1, "waiters=" + mv.waiters());
      // A handoff still wakes through the bypass with zero inbox fallback, and
      // the RtsLock-only MVAR edge settles AWAKE through awakeUnderLock.
      Object token = w.waitToken;
      check("slot2:block-token-edge", token instanceof WaitEdge, "" + token);
      putValue(p, p.main, mv, Integer.valueOf(41));
      check("slot2:block-woken",
          w.state == FiberState.READY && Integer.valueOf(41).equals(w.readHandoffRef(0))
              && p.cap.inbox.isEmpty(),
          "state=" + w.state);
      boolean edgeAwake = token instanceof WaitEdge we
          && we.kind == WaitEdge.Kind.MVAR
          && we.state() == WaitEdge.State.AWAKE;
      check("slot2:block-edge-awake", edgeAwake,
          "token=" + token
              + (token instanceof WaitEdge we2 ? " state=" + we2.state() : ""));
      // The woken fiber completes through its MVarPutResume cycle identically.
      p.cap.dispatchingFiber = w;
      w.state = FiberState.RUNNING;
      int st2 = runChainedHop(p, w);
      check("slot2:block-done", st2 == Abi.DONE
          && Integer.valueOf(41).equals(w.readHandoffRef(0)),
          "st=" + st2 + " r0=" + w.readHandoffRef(0));
    }
  }

  // ------------------------------------------------------- retired-switchpoint BLOCK (-)

  /**
   * A chained BLOCK with {@code noAsyncThrow} retired (a queued async request
   * exists process-wide) still parks and drains exactly through the slow arm.
   */
  private static void checkRetiredNoAsyncBlock() {
    try (Pump p = new Pump()) {
      // Retire the switchpoint first: queueing ends no-async-throw speculation.
      Fiber scratch = parkedFiber(p);
      scratch.enqueueAsync(new AsyncReq(
          0L, new HsException(HsException.USER, "slot2-retire"), "slot2", null));
      check("slot2:retired", !RtsSwitchPoints.isNoAsyncThrow(), "still pristine");
      MVar mv = new MVar();
      Fiber w = scheduledParkedFiber(p);
      parkTake(p, w, mv);
      // Unpark for re-dispatch (kept staged): the hop re-parks through the
      // slow arm (noAsyncThrow is retired above) and still returns BLOCK.
      check("slot2:retired-cancel", mv.cancel(w) && w.state == FiberState.READY, "");
      p.cap.dispatchingFiber = w;
      w.state = FiberState.RUNNING;
      int st = runChainedHop(p, w);
      check("slot2:retired-block", st == Abi.BLOCK && w.blockedOn == mv,
          "st=" + st + " blockedOn=" + w.blockedOn);
      // The queued async request is untouched by the MVar park path.
      check("slot2:retired-queued", scratch.hasPendingAsync(), "queue lost");
    }
  }

  // ------------------------------------------------------- direct resume (+)

  /**
   * A completed handoff to a staged fiber with a resumable RETURN_POINT top
   * resumes there directly: no extra {@code MVarPutResume} cycle, identical
   * end state (value delivered, mask restored, DONE).
   */
  private static void checkDirectResumeFires() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = maskedParkedFiber(p, 0x5A5AL);
      w.mask = 0x1111;
      parkTake(p, w, mv);
      check("slot2:direct-staged", w.next == MVarPutResume.takeFrame(), "" + w.next);
      putValue(p, p.main, mv, Integer.valueOf(7));
      // The bypass fired: next is the staged return point, not the resume frame.
      check("slot2:direct-fired", w.next == MaskFrame.frame(), "" + w.next);
      check("slot2:direct-woken",
          w.state == FiberState.READY && Integer.valueOf(7).equals(w.readHandoffRef(0))
              && p.cap.inbox.isEmpty(),
          "state=" + w.state);
      p.cap.dispatchingFiber = w;
      w.state = FiberState.RUNNING;
      int st = runChainedHop(p, w);
      check("slot2:direct-done", st == Abi.DONE, "st=" + st);
      check("slot2:direct-value", Integer.valueOf(7).equals(w.readHandoffRef(0)),
          "r0=" + w.readHandoffRef(0));
      check("slot2:direct-mask", w.mask == 0x5A5A, "mask=" + w.mask);
    }
  }

  /**
   * Async cancel-and-retry still flows through {@code MVarPutResume}: a
   * staged fiber that is cancelled and re-dispatched after a refill retries
   * the take instead of bypassing.
   */
  private static void checkCancelRetryPreserved() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = maskedParkedFiber(p, 0x5A5AL);
      w.mask = 0x1111;
      parkTake(p, w, mv);
      check("slot2:retry-staged", w.next == MVarPutResume.takeFrame(), "" + w.next);
      check("slot2:retry-cancel", mv.cancel(w), "cancel refused");
      check("slot2:retry-still-staged",
          w.next == MVarPutResume.takeFrame()
              && w.readHandoffRef(1) == mv
              && w.state == FiberState.READY,
          "next=" + w.next);
      // Refill the cell, then re-dispatch: the staged frame retries the take.
      Fiber filler = parkedFiber(p);
      p.cap.dispatchingFiber = filler;
      filler.r[1] = Integer.valueOf(9);
      check("slot2:retry-fill", mv.put(filler) == Abi.CONTINUE && mv.isFull(), "");
      p.cap.dispatchingFiber = w;
      int st = runChainedHop(p, w);
      check("slot2:retry-done", st == Abi.DONE, "st=" + st);
      check("slot2:retry-value", Integer.valueOf(9).equals(w.readHandoffRef(0)),
          "r0=" + w.readHandoffRef(0));
      check("slot2:retry-mask", w.mask == 0x5A5A, "mask=" + w.mask);
      check("slot2:retry-empty", mv.isEmpty() && mv.waiters() == 0, "");
    }
  }

  // ------------------------------------------------------- refusal legs (-)

  /** A corrupt pending still faults inside {@code MVarPutResume} (never bypassed). */
  private static void checkCorruptPendingFaults() {
    try (Pump p = new Pump()) {
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      f.mount(p.cap);
      f.next = MVarPutResume.takeFrame();
      f.r[1] = Integer.valueOf(1);
      int st = Dispatcher.runChained(f, p.cap);
      check("slot2:corrupt-fault", st == Abi.FAULT, "st=" + st);
    }
  }

  /**
   * A non-resumable top parks unstaged and is never clobbered: the handoff
   * wakes through the exact pre-slice path and the custom frame still runs.
   */
  private static void checkNonResumeNextKept() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = customTopFiber(p);
      p.cap.dispatchingFiber = w;
      int st = mv.take(w);
      check("slot2:custom-park", st == Abi.BLOCK && w.blockedOn == mv, "st=" + st);
      check("slot2:custom-unstaged", w.next != MVarPutResume.takeFrame()
          && w.next != MVarPutResume.readFrame()
          && w.next != MVarPutResume.frame(), "" + w.next);
      Info before = w.next;
      putValue(p, p.main, mv, Integer.valueOf(3));
      check("slot2:custom-kept", w.next == before, "" + w.next);
      check("slot2:custom-woken",
          w.state == FiberState.READY && Integer.valueOf(3).equals(w.readHandoffRef(0)),
          "state=" + w.state);
      p.cap.dispatchingFiber = w;
      w.state = FiberState.RUNNING;
      int st2 = runChainedHop(p, w);
      check("slot2:custom-done", st2 == Abi.DONE && "pong".equals(w.readHandoffRef(0)),
          "st=" + st2 + " r0=" + w.readHandoffRef(0));
    }
  }

  // ------------------------------------------------------- inbox + unmount words (+)

  /** Stale-token wakes stay refused; quiet drains leave the flag cleared. */
  private static void checkStaleDrain() {
    try (Pump p = new Pump()) {
      check("slot2:drain-quiet-flag", !p.cap.inboxPending, "flag set on fresh cap");
      p.cap.drainInbox();
      check("slot2:drain-quiet-still", !p.cap.inboxPending && p.cap.inbox.isEmpty(), "");
      MVar mv = new MVar();
      Fiber u = scheduledParkedFiber(p);
      p.cap.dispatchingFiber = u;
      check("slot2:stale-park", mv.take(u) == Abi.BLOCK, "");
      Object stale = u.waitToken;
      check("slot2:stale-cancel", mv.cancel(u), "");
      p.cap.dispatchingFiber = p.main;
      p.sched.postHandoffWake(u, stale);
      check("slot2:stale-fallback", !p.cap.inbox.isEmpty(), "no fallback message");
      p.cap.drainInbox();
      check("slot2:stale-noop",
          u.state == FiberState.READY && u.blockedOn == null && mv.waiters() == 0
              && p.cap.inbox.isEmpty() && !p.cap.inboxPending,
          "state=" + u.state);
    }
  }

  /** Clean unmounts keep a zero poll word; dirty ones still refresh exactly. */
  private static void checkSaveUnmountWords() {
    try (Pump p = new Pump()) {
      // Genuinely scheduled fibers (real scratch lanes, not private banks).
      Fiber clean = Fiber.newScheduledFiber(50_000, 1 << 16, false);
      clean.scheduler = p.sched;
      clean.capId = 0;
      clean.mount(p.cap);
      check("slot2:unmount-mounted", clean.mountedCap == p.cap && clean.isMounted(), "");
      clean.saveAndUnmount();
      check("slot2:unmount-clean",
          clean.mountedCap == null && clean.pollFlags == 0 && !clean.isMounted(),
          "flags=" + clean.pollFlags);
      Fiber dirty = Fiber.newScheduledFiber(50_000, 1 << 16, false);
      dirty.scheduler = p.sched;
      dirty.capId = 0;
      dirty.mount(p.cap);
      dirty.skipAsyncPoll = true;
      dirty.refreshPollFlags();
      check("slot2:unmount-dirty-setup",
          (dirty.pollFlags & Fiber.POLL_SKIP_BIT) != 0, "flags=" + dirty.pollFlags);
      dirty.saveAndUnmount();
      check("slot2:unmount-dirty",
          dirty.mountedCap == null && (dirty.pollFlags & Fiber.POLL_SKIP_BIT) != 0,
          "flags=" + dirty.pollFlags);
    }
  }

  // ------------------------------------------------------- chained batch (+)

  /** DONE code that records the errno-bound fiber observed during its hop. */
  private static final class BoundDoneCode extends Code {
    private final Info self;
    final Fiber[] seen;

    BoundDoneCode(String name, Fiber[] seen) {
      this.self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
      this.seen = seen;
    }

    @Override
    public int run(int label, Fiber f) {
      seen[0] = DeviceErrno.getBound();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Two DONE fibers through {@code stepCapabilityBatch}: in fast mode both
   * chain in one batch with per-hop errno publication and a clean restore;
   * otherwise the exact single-step fallback runs one fiber.
   */
  private static void checkBatchChaining() {
    try (Pump p = new Pump()) {
      Fiber[] seen1 = new Fiber[1];
      Fiber[] seen2 = new Fiber[1];
      Fiber f1 = p.sched.newFiber(0);
      Fiber f2 = p.sched.newFiber(0);
      f1.next = new BoundDoneCode("slot2-b1", seen1).info(0);
      f2.next = new BoundDoneCode("slot2-b2", seen2).info(0);
      check("slot2:batch-bound-clean", DeviceErrno.getBound() == null, "");
      // Step off the ingress-tick cadence boundary so the batch may chain.
      p.cap.ingressTick = 1;
      int ran = p.sched.stepCapabilityBatch(0, null, false, 10);
      if (fast()) {
        check("slot2:batch-ran", ran == 2, "ran=" + ran);
        check("slot2:batch-done",
            f1.state == FiberState.DONE && f2.state == FiberState.DONE,
            f1.state + "/" + f2.state);
        check("slot2:batch-errno-hops", seen1[0] == f1 && seen2[0] == f2,
            "seen=" + seen1[0] + "/" + seen2[0]);
        check("slot2:batch-errno-restored", DeviceErrno.getBound() == null, "");
      } else {
        check("slot2:batch-fallback", ran == 1, "ran=" + ran);
        int doneCount = (f1.state == FiberState.DONE ? 1 : 0)
            + (f2.state == FiberState.DONE ? 1 : 0);
        check("slot2:batch-fallback-one", doneCount == 1, "done=" + doneCount);
        check("slot2:batch-fallback-errno", DeviceErrno.getBound() == null, "");
      }
    }
  }

  public static void main(String[] args) throws Exception {
    failures = 0;
    checkBudgets();
    checkRunParity();
    checkChainedBlock();
    checkRetiredNoAsyncBlock();
    checkDirectResumeFires();
    checkCancelRetryPreserved();
    checkCorruptPendingFaults();
    checkNonResumeNextKept();
    checkStaleDrain();
    checkSaveUnmountWords();
    checkBatchChaining();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("ok slot2:quiet-steps " + quietOk);
    System.out.println("slot2-mvar-dispatch-trim-cases ok");
  }
}
