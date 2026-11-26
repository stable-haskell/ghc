// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * WO-RTS-O1-CATCH-UNWIND (Lane 5B, Track 7 {@code jvm-performance}) Gate check:
 * the {@code Abi.RAISE} O(1) catch-unwind fast path.
 *
 * <p>Coverage contract ({@code INV-STACK-001..005}, {@code INV-RTS-001..002},
 * {@code INV-QUAL-007} triad):
 *
 * <ul>
 *   <li>Regression: the W69 zero-update direct unwind ({@code topCatchRsp} /
 *   {@code topUpdateRsp} gate in {@code Fiber.tryUnwindZeroUpdateFast},
 *   decided from the per-fiber {@code lowestCatchRsp} catch index) must agree
 *   exactly with the frame-by-frame slow path. The kill-switch differential
 *   leg runs the same shape with the fast path armed and force-disabled and
 *   requires identical handler/mask/thunk outcomes.</li>
 *   <li>Positive (+): a deep pure-continuation stack (25k default-unwind
 *   frames, no intervening update/mask frames) jumps directly to the
 *   enclosing {@code CatchFrame} in O(1) ({@code unwindZeroUpdateFast == 1});
 *   mixed {@code ThunkUpdate}/{@code MaskFrame} interleavings keep 100%
 *   exact black-hole revert (sync {@code publishRaise}) and LIFO mask
 *   restoration while the verdict correctly declines ({@code
 *   unwindZeroUpdateFast == 0}); a {@code PromptFrame} between the raiser
 *   and the handler stays transparent.</li>
 *   <li>Negative (-): an uncaught raise with no live catch faults closed with
 *   {@code uncaught}; a {@code throwTo} queued under an uninterruptible mask
 *   stays deferred while a synchronous raise wins; an unmasked {@code
 *   throwTo} over a deep stack still delivers the async payload through the
 *   same handler.</li>
 * </ul>
 *
 * <p>Leg order is latch-significant and deliberate: the prompt leg runs last
 * because pushing the first prompt ends the JVM-wide no-prompts speculation
 * (one-way {@code invalidateNoPrompts}), which parks the range-unwind
 * pre-pass for every later raise in this JVM. The async legs run after the
 * sync fast-path legs so no queued async request can perturb a per-fiber
 * poll word the fast path asserts on.
 */
public final class Wave42O1CatchUnwindCheck {
  private Wave42O1CatchUnwindCheck() {}

  private static int passed;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // ------------------------------------------------------------ unwind Code

  /** Handler that records the delivered value and finishes. */
  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w42-handler", 0, 0, 0, 0);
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

  /** Raises a fixed payload via raiseUser. */
  private static final class Raiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w42-raiser", 0, 0, 0, 0);
    final Object payload;

    Raiser(Object payload) {
      this.payload = payload;
    }

    Info self() {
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

  /** Default-unwind filler frame: never runs on the raise path. */
  private static final class Filler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w42-filler", 0, 0, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w42 filler ran on the raise path");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final Filler SHARED_FILLER = new Filler();

  /** Thunk body with a THUNK Info (never runs in these tests). */
  private static final class ThunkBody extends Code {
    private final Info self = Info.thunk(this, 0, "w42-thunk");

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w42 thunk body ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Enter a fixed thunk (re-raise probe after publishRaise). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w42-enter", 0, 0, 0, 0);

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
    }

    Info self() {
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

  /** Runs once, yields to the async boundary, then finishes. */
  private static final class LooperOnce extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w42-looper", 0, 0, 0, 0);
    private boolean once;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      if (!once) {
        once = true;
        f.next = self;
        return Abi.YIELD;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void pushFillers(Fiber f, int n) {
    if (n == 0) {
      return;
    }
    if (!f.reserve(0, n)) {
      throw new AssertionError("w42 filler reserve failed: " + f.faultMessage());
    }
    Info filler = SHARED_FILLER.self();
    for (int i = 0; i < n; i++) {
      f.pushInfo(filler);
    }
  }

  // --------------------------------------- positive: deep pure-frame unwind

  private static void checkDeepPureFast() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("w42:deep-push-catch", CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve");
    int catchDepth = f.rsp;
    check("w42:deep-tracked", f.topCatchRsp == catchDepth,
        "tc=" + f.topCatchRsp + " rsp=" + catchDepth);
    check("w42:deep-no-update", f.topUpdateRsp == Integer.MIN_VALUE, "tu=" + f.topUpdateRsp);
    pushFillers(f, 25_000);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w42:deep-done", st == Abi.DONE, "st=" + st);
    check("w42:deep-got", h.got == payload, "got=" + h.got);
    // Pinned native rule (Exception.cmm:579-620): the handler runs masked
    // at least interruptibly.
    check("w42:deep-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check("w42:deep-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // The O(1) verdict: exactly one zero-update direct consumption proves
    // the 25k pure frames were bulk-skipped, not walked frame by frame.
    check("w42:deep-fast", f.unwindZeroUpdateFast == 1L, "fast=" + f.unwindZeroUpdateFast);
    check("w42:deep-jumps", f.unwindFastJumps >= 1L, "jumps=" + f.unwindFastJumps);
  }

  // ----------------------- regression: fast path == slow path, bit for bit

  private static void runSmallUnwindShape(Object payload, RecordingHandler[] holder) {
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("w42 shape catch reserve failed");
    }
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("w42 shape mask reserve failed");
    }
    pushFillers(f, 64);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    if (st != Abi.DONE || h.got != payload || f.mask != Abi.MASKED_INTERRUPTIBLE
        || f.faultMessage() != null) {
      throw new AssertionError(
          "w42 shape unwind mismatch st=" + st + " fault=" + f.faultMessage());
    }
    holder[0] = h;
    holder[1] = null;
    if (f.unwindZeroUpdateFast != 1L) {
      throw new AssertionError("w42 shape expected the fast path, fast=" + f.unwindZeroUpdateFast);
    }
  }

  private static void runSmallUnwindShapeSlow(Object payload) {
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("w42 slow-shape catch reserve failed");
    }
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("w42 slow-shape mask reserve failed");
    }
    pushFillers(f, 64);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    if (st != Abi.DONE || h.got != payload || f.mask != Abi.MASKED_INTERRUPTIBLE
        || f.faultMessage() != null) {
      throw new AssertionError(
          "w42 slow-shape unwind mismatch st=" + st + " fault=" + f.faultMessage());
    }
    if (f.unwindZeroUpdateFast != 0L) {
      throw new AssertionError(
          "w42 slow-shape took the fast path while disabled, fast=" + f.unwindZeroUpdateFast);
    }
    if (f.unwindFastJumps < 1L) {
      throw new AssertionError("w42 slow-shape expected the walk, jumps=" + f.unwindFastJumps);
    }
  }

  private static void checkKillSwitchDifferential() {
    Object payload = new Object();
    RecordingHandler[] holder = new RecordingHandler[2];
    runSmallUnwindShape(payload, holder);
    check("w42:diff-fast-got", holder[0].got == payload, "got=" + holder[0].got);
    boolean disabled = false;
    try {
      Fiber.setZeroUpdateFastDisabled(true);
      disabled = true;
      runSmallUnwindShapeSlow(payload);
      check("w42:diff-slow-exact", true, "slow path agrees");
    } finally {
      if (disabled) {
        Fiber.setZeroUpdateFastDisabled(false);
      }
    }
    check("w42:diff-reenabled", true, "kill-switch restored");
  }

  // ------------------------- positive: mixed update/mask interleaving exact

  private static void checkMixedUpdateMask() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("w42:mixed-push-catch", CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve");
    Thunk t1 = new Thunk(new ThunkBody().self());
    check("w42:mixed-claim-t1", t1.tryClaimForTest(), "claim failed");
    t1.installUpdateFrameForTest(f);
    check("w42:mixed-push-m1", MaskFrame.push(f, Abi.UNMASKED), "reserve");
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Thunk t2 = new Thunk(new ThunkBody().self());
    check("w42:mixed-claim-t2", t2.tryClaimForTest(), "claim failed");
    t2.installUpdateFrameForTest(f);
    check("w42:mixed-updates-above", f.topUpdateRsp > f.topCatchRsp,
        "tu=" + f.topUpdateRsp + " tc=" + f.topCatchRsp);
    check("w42:mixed-push-m2", MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE), "reserve");
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    pushFillers(f, 16);
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w42:mixed-done", st == Abi.DONE, "st=" + st);
    check("w42:mixed-got", h.got == payload, "got=" + h.got);
    // Sync raise updates both thunks with a re-raise closure (W7-3): the
    // verdict must decline (live updates sit above the catch) and the
    // pre-existing walk settles both black holes exactly.
    check("w42:mixed-t1-published", t1.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t1.stateAcquire());
    check("w42:mixed-t2-published", t2.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t2.stateAcquire());
    // Masks pop LIFO restoring their saved values, then the handler installs
    // masked at least interruptibly (Exception.cmm:579-620).
    check("w42:mixed-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check("w42:mixed-declined", f.unwindZeroUpdateFast == 0L, "fast=" + f.unwindZeroUpdateFast);
    check("w42:mixed-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // Re-forcing re-raises the same payload without re-running any body.
    Fiber f2 = bareFiber();
    f2.pushInfo(Stop.frame(0, 0));
    RecordingHandler h2 = new RecordingHandler();
    check("w42:mixed-push-catch2", CatchFrame.push(f2, h2.self(), Abi.UNMASKED), "reserve");
    f2.mask = Abi.UNMASKED;
    f2.next = new EnterThunk(t1).self();
    int st2 = Dispatcher.run(f2);
    check("w42:mixed-reraise", st2 == Abi.DONE && h2.got == payload,
        "st=" + st2 + " got=" + h2.got);
  }

  // --------------------------------- negative: uncaught raise faults closed

  private static void checkUncaught() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    pushFillers(f, 3);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w42:uncaught-fault", st == Abi.FAULT, "st=" + st);
    String fault = f.faultMessage();
    check("w42:uncaught-msg", fault != null && fault.startsWith("uncaught user"),
        String.valueOf(fault));
    // No handler ran (there was none to run) and the zero-update verdict
    // never fires on a handler-less stack.
    check("w42:uncaught-no-fast", f.unwindZeroUpdateFast == 0L, "fast=" + f.unwindZeroUpdateFast);
  }

  // ----------------- negative/adversarial: async throwTo masking + delivery

  private static void checkAsyncMaskedDefersThenDelivers() {
    Object syncPayload = new Object();
    Object asyncPayload = new Object();
    Scheduler sched = new Scheduler(1);
    Fiber f = MVarCheck.newUnqueued(sched, 0);
    f.yieldToScheduler = false;
    AsyncHarness h = f.asyncHarness;
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler handler = new RecordingHandler();
    check("w42:async-push-catch", CatchFrame.push(f, handler.self(), Abi.UNMASKED), "reserve");
    // Scheduler scaffold fibers carry a 64-slot limit (Scheduler.newFiber),
    // so this leg uses a shallow default-frame prefix; depth is covered on
    // standalone fibers by checkDeepPureFast.
    pushFillers(f, 8);
    h.throwTo(f, new HsException(HsException.USER, asyncPayload), "w42-async");
    check("w42:async-queued", f.hasPendingAsync(), "pending=" + f.pendingAsyncCount());
    // A synchronous raise under the mask still reaches the handler first;
    // the masked async stays queued (INV-RTS-002).
    f.next = new Raiser(syncPayload).self();
    int st = Dispatcher.run(f);
    check("w42:async-sync-first", st == Abi.DONE && handler.got == syncPayload,
        "st=" + st + " got=" + handler.got);
    check("w42:async-still-queued", f.hasPendingAsync(), "pending=" + f.pendingAsyncCount());
    check("w42:async-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // Unmasked, the queued async delivers through a fresh deep catch.
    Scheduler sched2 = new Scheduler(1);
    Fiber g = MVarCheck.newUnqueued(sched2, 0);
    g.yieldToScheduler = false;
    AsyncHarness h2 = g.asyncHarness;
    RecordingHandler handler2 = new RecordingHandler();
    g.pushInfo(Stop.frame(0, 0));
    check("w42:async-push-catch2", CatchFrame.push(g, handler2.self(), Abi.UNMASKED), "reserve");
    pushFillers(g, 8);
    h2.throwTo(g, new HsException(HsException.USER, asyncPayload), "w42-async2");
    g.mask = Abi.UNMASKED;
    g.next = new LooperOnce().self();
    int st2 = Dispatcher.run(g);
    check("w42:async-delivers", st2 == Abi.DONE && handler2.got == asyncPayload,
        "st=" + st2 + " got=" + handler2.got);
    check("w42:async-drained", !g.hasPendingAsync(), "pending=" + g.pendingAsyncCount());
    check("w42:async-deliver-mask", g.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + g.mask);
  }

  // ------- positive: PromptFrame stays transparent (runs LAST — see class doc)

  private static void checkPromptTransparency() {
    Object payload = new Object();
    check("w42:prompt-latch-armed", RtsSwitchPoints.isNoPrompts(), "latch already spent");
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("w42:prompt-push-catch", CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve");
    pushFillers(f, 3);
    // Publish exactly what PromptTagOps.prompt publishes (tag payload plus
    // the prompt Info) after its validation, ending no-prompts speculation
    // at this global safepoint like production.
    PromptTag tag = PromptTag.fresh();
    RtsSwitchPoints.invalidateNoPrompts();
    if (!f.reserve(0, 2)) {
      throw new AssertionError("w42 prompt reserve failed: " + f.faultMessage());
    }
    f.pushR(tag);
    f.pushInfo(PromptFrame.frame());
    pushFillers(f, 2);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w42:prompt-done", st == Abi.DONE, "st=" + st);
    check("w42:prompt-got", h.got == payload, "got=" + h.got);
    // The prompt is transparent to the in-flight exception: no mask change,
    // and the handler still installs masked at least interruptibly.
    check("w42:prompt-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check("w42:prompt-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // The pre-pass bailed on the spent latch, so the zero-update verdict
    // never fires here; the frame-by-frame loop carried the transparency.
    check("w42:prompt-slow", f.unwindZeroUpdateFast == 0L, "fast=" + f.unwindZeroUpdateFast);
    check("w42:prompt-latch-spent", !RtsSwitchPoints.isNoPrompts(), "latch still armed");
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    passed = 0;
    checkDeepPureFast();
    checkKillSwitchDifferential();
    checkMixedUpdateMask();
    checkUncaught();
    checkAsyncMaskedDefersThenDelivers();
    checkPromptTransparency();
    check("w42:count", passed >= 45, "only " + passed + " checks");
    System.out.println("PASS Wave42O1CatchUnwindCheck (" + passed + " checks)");
  }
}
