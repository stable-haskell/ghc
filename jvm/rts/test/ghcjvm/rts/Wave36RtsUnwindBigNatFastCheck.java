// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Random;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 69 Gate-6 check: finish/verify/measure the {@code jvm/rts} unwind,
 * {@code BigNatOps}, {@code MVar} and {@code StmTxn} fast paths.
 *
 * <ul>
 *   <li>Fiber: the W69 O(1) zero-update direct unwind ({@code topCatchRsp} /
 *   {@code topUpdateRsp} gate in {@code Fiber.tryUnwindZeroUpdateFast}).
 *   {@code catch#} / {@code raiseIO#} over zero live {@code ThunkUpdate}
 *   frames consume straight to the handler with only inline {@code MaskFrame}
 *   restores plus default-frame bulk skips (counter {@code
 *   unwindZeroUpdateFast} proves the leg ran); intervening {@code
 *   ThunkUpdate} blackhole settlement ({@code publishRaise} on a sync raise,
 *   {@code revertBlackhole} on {@code STACK_OVERFLOW}) and {@code MaskState}
 *   restoration stay exact via the pre-existing walk (INV-STACK-002,
 *   INV-RTS-002); async {@code throwTo} under masking still defers and then
 *   delivers through the same handler.</li>
 *   <li>BigNatOps: 1..256-limb {@link BigInteger} differential parity for
 *   {@code mul} / {@code sqr} / {@code show} (Karatsuba above the measured
 *   32-limb threshold, divide-and-conquer base-10^19 {@code show}, fast
 *   small-limb legs), plus crossover-boundary agreement at 31/32/33 and
 *   63/64/65 limbs.</li>
 *   <li>MVar/STM: concurrent relay + producer/consumer stress over the
 *   uncontended CAS legs, pooled {@code StmTxn} reuse, retry/wake, flat and
 *   general commits with conservation.</li>
 *   <li>Paired microbenchmarks reporting exact before/after ns/op for {@code
 *   BigNat} {@code mul} / {@code show} (old {@code BigInteger} leg vs the
 *   pure-limb fast leg, same JVM, same inputs) and {@code Fiber} catch
 *   unwind (walk vs zero-update direct, toggled by the W69 kill-switch).</li>
 * </ul>
 */
public final class Wave36RtsUnwindBigNatFastCheck {
  private Wave36RtsUnwindBigNatFastCheck() {}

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
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w36-handler", 0, 0, 0, 0);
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
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w36-raiser", 0, 0, 0, 0);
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

  /** Raises a fixed-tag HsException (for STACK_OVERFLOW revert coverage). */
  private static final class TagRaiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w36-tag-raiser", 0, 0, 0, 0);
    final HsException ex;

    TagRaiser(HsException ex) {
      this.ex = ex;
    }

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(ex);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Default-unwind filler frame: never runs on the raise path. */
  private static final class Filler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w36-filler", 0, 0, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w36 filler ran on the raise path");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body with a THUNK Info (never runs in these tests). */
  private static final class ThunkBody extends Code {
    private final Info self = Info.thunk(this, 0, "w36-thunk");

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w36 thunk body ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Enter a fixed thunk (re-raise probe after publishRaise). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w36-enter", 0, 0, 0, 0);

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

  private static void pushFillers(Fiber f, int n) {
    for (int i = 0; i < n; i++) {
      f.pushInfo(new Filler().self());
    }
  }

  // ------------------------------------------------------------ unwind: tops

  private static void checkUnwindTopsInit() {
    Fiber f = bareFiber();
    check("w36:tops-catch-init", f.topCatchRsp == Integer.MAX_VALUE, "tc=" + f.topCatchRsp);
    check("w36:tops-update-init", f.topUpdateRsp == Integer.MIN_VALUE, "tu=" + f.topUpdateRsp);
    check("w36:tops-fast-init", f.unwindZeroUpdateFast == 0L, "fast=" + f.unwindZeroUpdateFast);
    check("w36:tops-jumps-init", f.unwindFastJumps == 0L, "jumps=" + f.unwindFastJumps);
  }

  private static void checkCatchOnTopFast() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("w36:top-push-catch", CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve");
    int catchDepth = f.rsp;
    check("w36:top-tracked", f.topCatchRsp == catchDepth,
        "tc=" + f.topCatchRsp + " rsp=" + catchDepth);
    check("w36:top-no-update", f.topUpdateRsp == Integer.MIN_VALUE, "tu=" + f.topUpdateRsp);
    pushFillers(f, 2);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w36:top-done", st == Abi.DONE, "st=" + st);
    check("w36:top-got", h.got == payload, "got=" + h.got);
    // Pinned native rule (Exception.cmm:579-620): the handler runs masked
    // at least interruptibly.
    check("w36:top-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check("w36:top-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    check("w36:top-fast", f.unwindZeroUpdateFast == 1L, "fast=" + f.unwindZeroUpdateFast);
    check("w36:top-jumps", f.unwindFastJumps == 1L, "jumps=" + f.unwindFastJumps);
    // Empty-state invariant: the final catch was consumed by the handler
    // install, so zero catches remain and the gate parks at empty.
    check("w36:top-drained", f.topCatchRsp == Integer.MAX_VALUE, "tc=" + f.topCatchRsp);
  }

  private static void checkCatchUnderMasksFast() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("w36:masks-push-catch", CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve");
    int masksCatchDepth = f.rsp;
    check("w36:masks-push-m0", MaskFrame.push(f, Abi.UNMASKED), "reserve");
    check("w36:masks-push-m1",
        MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE), "reserve");
    check("w36:masks-push-m2",
        MaskFrame.push(f, Abi.MASKED_UNINTERRUPTIBLE), "reserve");
    pushFillers(f, 3);
    // Live-state invariant: while the catch is live before the unwind, the
    // gate names it exactly.
    check("w36:masks-tracked-live", f.topCatchRsp == masksCatchDepth,
        "tc=" + f.topCatchRsp + " catch=" + masksCatchDepth);
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w36:masks-done", st == Abi.DONE, "st=" + st);
    check("w36:masks-got", h.got == payload, "got=" + h.got);
    // Masks pop LIFO restoring their saved values, then the handler
    // installs masked at least interruptibly (Exception.cmm:579-620).
    check("w36:masks-restored", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check("w36:masks-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    check("w36:masks-fast", f.unwindZeroUpdateFast == 1L, "fast=" + f.unwindZeroUpdateFast);
    check("w36:masks-jumps", f.unwindFastJumps >= 1L, "jumps=" + f.unwindFastJumps);
    // Empty-state invariant (09d400180 repair): the final catch was consumed
    // by the handler install, so zero catches remain and the gate parks at
    // empty. The old `!= MAX_VALUE` pinned the stale-high value the
    // never-shrunk gate left behind, not a live catch.
    check("w36:masks-tracked", f.topCatchRsp == Integer.MAX_VALUE,
        "tc=" + f.topCatchRsp);
  }

  private static void checkNestedCatchInnerWins() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler outer = new RecordingHandler();
    RecordingHandler inner = new RecordingHandler();
    check("w36:nest-push-outer", CatchFrame.push(f, outer.self(), Abi.UNMASKED), "reserve");
    int outerDepth = f.rsp;
    check("w36:nest-push-inner", CatchFrame.push(f, inner.self(), Abi.UNMASKED), "reserve");
    int innerDepth = f.rsp;
    check("w36:nest-tracked-inner", f.topCatchRsp == innerDepth,
        "tc=" + f.topCatchRsp + " inner=" + innerDepth);
    pushFillers(f, 2);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w36:nest-done", st == Abi.DONE, "st=" + st);
    check("w36:nest-inner-got", inner.got == payload, "got=" + inner.got);
    check("w36:nest-outer-quiet", outer.got == null, "outer=" + outer.got);
    check("w36:nest-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    check("w36:nest-fast", f.unwindZeroUpdateFast == 1L, "fast=" + f.unwindZeroUpdateFast);
    // Live-outer invariant: the inner catch was consumed but the outer catch
    // is still live, so the gate repairs to the outer depth (never stale,
    // never empty).
    check("w36:nest-tracked-outer", f.topCatchRsp == outerDepth,
        "tc=" + f.topCatchRsp + " outer=" + outerDepth);
  }

  // ------------------------------------------- unwind: intervening updates

  private static void checkInterveningUpdatePublishRaise() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("w36:upd-push-catch", CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve");
    Thunk t = new Thunk(new ThunkBody().self());
    check("w36:upd-claim", t.tryClaimForTest(), "claim failed");
    t.installUpdateFrameForTest(f);
    check("w36:upd-tracked", f.topUpdateRsp > f.topCatchRsp,
        "tu=" + f.topUpdateRsp + " tc=" + f.topCatchRsp);
    pushFillers(f, 1);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w36:upd-done", st == Abi.DONE, "st=" + st);
    check("w36:upd-got", h.got == payload, "got=" + h.got);
    // Sync raise updates the thunk to re-raise (W7-3), it does not revert it.
    check("w36:upd-published", t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
    // The zero-update verdict cannot fire with a live update above the catch.
    check("w36:upd-slow", f.unwindZeroUpdateFast == 0L, "fast=" + f.unwindZeroUpdateFast);
    check("w36:upd-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // Re-forcing re-raises the same payload without re-running any body.
    Fiber f2 = bareFiber();
    f2.pushInfo(Stop.frame(0, 0));
    RecordingHandler h2 = new RecordingHandler();
    check("w36:upd-push-catch2", CatchFrame.push(f2, h2.self(), Abi.UNMASKED), "reserve");
    f2.mask = Abi.UNMASKED;
    f2.next = new EnterThunk(t).self();
    int st2 = Dispatcher.run(f2);
    check("w36:upd-reraise", st2 == Abi.DONE && h2.got == payload,
        "st=" + st2 + " got=" + h2.got);
  }

  private static void checkOverflowRevertsBlackhole() {
    Object payload = new Object();
    HsException overflow = new HsException(HsException.STACK_OVERFLOW, payload);
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("w36:ovf-push-catch", CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve");
    Thunk t = new Thunk(new ThunkBody().self());
    check("w36:ovf-claim", t.tryClaimForTest(), "claim failed");
    t.installUpdateFrameForTest(f);
    pushFillers(f, 1);
    f.mask = Abi.UNMASKED;
    f.next = new TagRaiser(overflow).self();
    int st = Dispatcher.run(f);
    check("w36:ovf-done", st == Abi.DONE, "st=" + st);
    check("w36:ovf-got", h.got == payload, "got=" + h.got);
    // STACK_OVERFLOW reverts instead of publishing (R3-2): re-claimable.
    check("w36:ovf-reverted", t.tryClaimForTest(), "state=" + t.stateAcquire());
    check("w36:ovf-slow", f.unwindZeroUpdateFast == 0L, "fast=" + f.unwindZeroUpdateFast);
    check("w36:ovf-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
  }

  private static void checkStaleTopDeclinesExact() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("w36:stale-push-catch", CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve");
    Thunk t = new Thunk(new ThunkBody().self());
    check("w36:stale-claim", t.tryClaimForTest(), "claim failed");
    int depthBefore = f.rsp;
    t.installUpdateFrameForTest(f);
    check("w36:stale-pushed", f.rsp == depthBefore + 2, "rsp=" + f.rsp);
    // Normal completion pops the update pair and drops the stale side entry.
    // Slot-12 decay parks the gate at MIN_VALUE once zero updates remain, so
    // re-stage the exact pre-decay stale-high value explicitly: with zero
    // live updates left, a stale-high tracked top must still decline (never
    // misfire, INV-TEST-003) while the exact scan + walk still delivers.
    int staleHigh = f.topUpdateRsp;
    Object updatee = f.popThunkUpdatee();
    check("w36:stale-pop", updatee == (Object) t, "updatee=" + updatee);
    f.dropTopSpecialIf(ThunkUpdate.frame());
    f.topUpdateRsp = staleHigh;
    pushFillers(f, 1);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w36:stale-done", st == Abi.DONE, "st=" + st);
    check("w36:stale-got", h.got == payload, "got=" + h.got);
    check("w36:stale-declined", f.unwindZeroUpdateFast == 0L,
        "fast=" + f.unwindZeroUpdateFast);
    check("w36:stale-walk-ran", f.unwindFastJumps >= 1L, "jumps=" + f.unwindFastJumps);
    check("w36:stale-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
  }

  // ------------------------------------------- unwind: async throwTo masking

  private static void checkAsyncThrowToMasked() {
    Object syncPayload = new Object();
    Object asyncPayload = new Object();
    Scheduler sched = new Scheduler(1);
    Fiber f = MVarCheck.newUnqueued(sched, 0);
    f.yieldToScheduler = false;
    AsyncHarness h = f.asyncHarness;
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler handler = new RecordingHandler();
    check("w36:async-push-catch", CatchFrame.push(f, handler.self(), Abi.UNMASKED), "reserve");
    h.throwTo(f, new HsException(HsException.USER, asyncPayload), "w36-async");
    check("w36:async-queued", f.hasPendingAsync(), "pending=" + f.pendingAsyncCount());
    // A synchronous raise under the mask still reaches the handler first;
    // the masked async stays queued (INV-RTS-002).
    f.next = new Raiser(syncPayload).self();
    int st = Dispatcher.run(f);
    check("w36:async-sync-first", st == Abi.DONE && handler.got == syncPayload,
        "st=" + st + " got=" + handler.got);
    check("w36:async-still-queued", f.hasPendingAsync(),
        "pending=" + f.pendingAsyncCount());
    check("w36:async-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // Unmasked, the queued async delivers through a fresh catch.
    Scheduler sched2 = new Scheduler(1);
    Fiber g = MVarCheck.newUnqueued(sched2, 0);
    g.yieldToScheduler = false;
    AsyncHarness h2 = g.asyncHarness;
    RecordingHandler handler2 = new RecordingHandler();
    g.pushInfo(Stop.frame(0, 0));
    check("w36:async-push-catch2", CatchFrame.push(g, handler2.self(), Abi.UNMASKED), "reserve");
    h2.throwTo(g, new HsException(HsException.USER, asyncPayload), "w36-async2");
    g.mask = Abi.UNMASKED;
    g.next = new LooperOnce().self();
    int st2 = Dispatcher.run(g);
    check("w36:async-delivers", st2 == Abi.DONE && handler2.got == asyncPayload,
        "st=" + st2 + " got=" + handler2.got);
    check("w36:async-drained", !g.hasPendingAsync(), "pending=" + g.pendingAsyncCount());
  }

  /** Runs once, yields to the async boundary, then finishes. */
  private static final class LooperOnce extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "w36-looper", 0, 0, 0, 0);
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

  // ------------------------------------------- unwind: before/after timings

  private static double timeNsPerOp(Runnable warm, Runnable op, long ops) {
    warm.run();
    long t0 = System.nanoTime();
    for (long i = 0; i < ops; i++) {
      op.run();
    }
    return (double) (System.nanoTime() - t0) / (double) ops;
  }

  /** One raise through catch + mask + fillers, asserting the same outcome. */
  private static void runUnwindOnce(Object payload, RecordingHandler[] holder) {
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("w36 bench catch reserve failed");
    }
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("w36 bench mask reserve failed");
    }
    pushFillers(f, 2);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    if (st != Abi.DONE || h.got != payload || f.faultMessage() != null) {
      throw new AssertionError(
          "w36 bench unwind mismatch st=" + st + " fault=" + f.faultMessage());
    }
    holder[0] = h;
  }

  private static void checkUnwindBeforeAfter() {
    Object payload = new Object();
    // Warm both legs.
    Fiber.setZeroUpdateFastDisabled(true);
    for (int i = 0; i < 1_000; i++) {
      runUnwindOnce(payload, new RecordingHandler[1]);
    }
    Fiber.setZeroUpdateFastDisabled(false);
    for (int i = 0; i < 1_000; i++) {
      runUnwindOnce(payload, new RecordingHandler[1]);
    }
    // Before: exact pre-W69 scan + walk.
    Fiber.setZeroUpdateFastDisabled(true);
    double beforeNs =
        timeNsPerOp(
            () -> {
              for (int i = 0; i < 1_000; i++) {
                runUnwindOnce(payload, new RecordingHandler[1]);
              }
            },
            () -> runUnwindOnce(payload, new RecordingHandler[1]),
            5_000);
    // After: W69 zero-update direct unwind.
    Fiber.setZeroUpdateFastDisabled(false);
    double afterNs =
        timeNsPerOp(
            () -> {
              for (int i = 0; i < 1_000; i++) {
                runUnwindOnce(payload, new RecordingHandler[1]);
              }
            },
            () -> runUnwindOnce(payload, new RecordingHandler[1]),
            5_000);
    // Engagement proof on a fresh fiber per leg.
    Fiber slowFiber = bareFiber();
    slowFiber.pushInfo(Stop.frame(0, 0));
    RecordingHandler slowH = new RecordingHandler();
    CatchFrame.push(slowFiber, slowH.self(), Abi.UNMASKED);
    MaskFrame.push(slowFiber, Abi.UNMASKED);
    pushFillers(slowFiber, 2);
    slowFiber.mask = Abi.UNMASKED;
    slowFiber.next = new Raiser(payload).self();
    Fiber.setZeroUpdateFastDisabled(true);
    int slowSt = Dispatcher.run(slowFiber);
    Fiber fastFiber = bareFiber();
    fastFiber.pushInfo(Stop.frame(0, 0));
    RecordingHandler fastH = new RecordingHandler();
    CatchFrame.push(fastFiber, fastH.self(), Abi.UNMASKED);
    MaskFrame.push(fastFiber, Abi.UNMASKED);
    pushFillers(fastFiber, 2);
    fastFiber.mask = Abi.UNMASKED;
    fastFiber.next = new Raiser(payload).self();
    Fiber.setZeroUpdateFastDisabled(false);
    int fastSt = Dispatcher.run(fastFiber);
    System.out.println("w36: unwind before ns/op=" + beforeNs);
    System.out.println("w36: unwind after ns/op=" + afterNs);
    check("w36:bench-slow-done", slowSt == Abi.DONE && slowH.got == payload, "st=" + slowSt);
    check("w36:bench-slow-leg", slowFiber.unwindZeroUpdateFast == 0L,
        "fast=" + slowFiber.unwindZeroUpdateFast);
    check("w36:bench-fast-done", fastSt == Abi.DONE && fastH.got == payload, "st=" + fastSt);
    check("w36:bench-fast-leg", fastFiber.unwindZeroUpdateFast == 1L,
        "fast=" + fastFiber.unwindZeroUpdateFast);
    // Same observable outcome from both legs.
    check("w36:bench-same-mask", slowFiber.mask == fastFiber.mask,
        "slow=" + slowFiber.mask + " fast=" + fastFiber.mask);
    check("w36:bench-times-sane",
        beforeNs > 0.0 && afterNs > 0.0 && beforeNs < 10_000_000.0 && afterNs < 10_000_000.0,
        "before=" + beforeNs + " after=" + afterNs);
  }

  private static void checkCatchCompiledFast() {
    Object payload = new Object();
    Object closure = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    Filler popCatch = new Filler();
    check("w36:comp-push",
        CatchFrame.pushCompiledWithPop(f, h.self(), closure, Abi.UNMASKED, popCatch.self()),
        "reserve");
    // pushCompiledWithPop records COMPILED then pushes the popCatch return
    // point one slot above, so the tracked catch sits one below the top.
    check("w36:comp-tracked", f.topCatchRsp == f.rsp - 1,
        "tc=" + f.topCatchRsp + " rsp=" + f.rsp);
    pushFillers(f, 2);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check("w36:comp-done", st == Abi.DONE, "st=" + st);
    check("w36:comp-got", h.got == payload, "got=" + h.got);
    check("w36:comp-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check("w36:comp-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    check("w36:comp-fast", f.unwindZeroUpdateFast == 1L, "fast=" + f.unwindZeroUpdateFast);
    // Empty-state invariant for the compiled geometry: the fused catch was
    // consumed by the handler install, so zero catches remain.
    check("w36:comp-drained", f.topCatchRsp == Integer.MAX_VALUE, "tc=" + f.topCatchRsp);
  }

  // ------------------------------------------------------------ BigNat: shape

  private static Info IS;
  private static Info IP;
  private static Info IN;

  /** Unsigned magnitude of little-endian limbs. */
  private static BigInteger magOf(long... limbs) {
    byte[] be = new byte[limbs.length * 8 + 1];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[limbs.length - 1 - i];
      int off = 1 + i * 8;
      be[off] = (byte) (w >>> 56);
      be[off + 1] = (byte) (w >>> 48);
      be[off + 2] = (byte) (w >>> 40);
      be[off + 3] = (byte) (w >>> 32);
      be[off + 4] = (byte) (w >>> 24);
      be[off + 5] = (byte) (w >>> 16);
      be[off + 6] = (byte) (w >>> 8);
      be[off + 7] = (byte) w;
    }
    return new BigInteger(be);
  }

  /** Exactly n little-endian limbs of a non-negative value (zero-padded). */
  private static long[] toLimbs(BigInteger v, int n) {
    if (v.signum() < 0) {
      throw new AssertionError("toLimbs of negative " + v);
    }
    byte[] be = v.toByteArray();
    int start = be.length > 0 && be[0] == 0 ? 1 : 0;
    int magLen = be.length - start;
    if (magLen > n * 8) {
      throw new AssertionError("value needs more than " + n + " limbs: " + v);
    }
    byte[] padded = new byte[n * 8];
    System.arraycopy(be, start, padded, n * 8 - magLen, magLen);
    long[] limbs = new long[n];
    for (int i = 0; i < n; i++) {
      int off = n * 8 - (i + 1) * 8;
      limbs[i] =
          ((long) (padded[off] & 0xFF) << 56)
              | ((long) (padded[off + 1] & 0xFF) << 48)
              | ((long) (padded[off + 2] & 0xFF) << 40)
              | ((long) (padded[off + 3] & 0xFF) << 32)
              | ((long) (padded[off + 4] & 0xFF) << 24)
              | ((long) (padded[off + 5] & 0xFF) << 16)
              | ((long) (padded[off + 6] & 0xFF) << 8)
              | ((long) (padded[off + 7] & 0xFF));
    }
    return limbs;
  }

  private static BigInteger limbsToBig(long[] limbs, int n) {
    byte[] be = new byte[n * 8 + 1];
    for (int i = 0; i < n; i++) {
      long w = limbs[n - 1 - i];
      int off = 1 + i * 8;
      be[off] = (byte) (w >>> 56);
      be[off + 1] = (byte) (w >>> 48);
      be[off + 2] = (byte) (w >>> 40);
      be[off + 3] = (byte) (w >>> 32);
      be[off + 4] = (byte) (w >>> 24);
      be[off + 5] = (byte) (w >>> 16);
      be[off + 6] = (byte) (w >>> 8);
      be[off + 7] = (byte) w;
    }
    return new BigInteger(be);
  }

  private static int effLen(long[] limbs, int n) {
    int e = n;
    while (e > 0 && limbs[e - 1] == 0L) {
      e--;
    }
    return e;
  }

  private static BigInteger randomMag(Random rng, int n) {
    long[] limbs = new long[n];
    for (int k = 0; k < n; k++) {
      limbs[k] = rng.nextLong();
    }
    if (limbs[n - 1] == 0L) {
      limbs[n - 1] = 1L;
    }
    return limbsToBig(limbs, n);
  }

  private static void verifyTriple(BigInteger a, BigInteger b, String tag) {
    long[] la = toLimbs(a, Math.max(1, (a.bitLength() + 63) / 64));
    long[] lb = toLimbs(b, Math.max(1, (b.bitLength() + 63) / 64));
    int na = effLen(la, la.length);
    int nb = effLen(lb, lb.length);
    long[] p = BigNatOps.mulLimbs(la, na, lb, nb);
    check(tag + ":mul",
        limbsToBig(p, p.length).equals(a.multiply(b)),
        "a=" + a.bitLength() + "b b=" + b.bitLength() + "b");
    long[] s = BigNatOps.sqrLimbs(la, na);
    check(tag + ":sqr",
        limbsToBig(s, s.length).equals(a.multiply(a)), "a=" + a.bitLength() + "b");
    String show = BigNatOps.decimalStringFromMag(Arrays.copyOf(la, Math.max(na, 1)));
    check(tag + ":show", a.toString().equals(show), "a=" + a.bitLength() + "b");
  }

  private static void checkBigNatDifferential() {
    IS = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
    IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
    IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
    Random rng = new Random(0x36B69L);
    int[] sizes = {1, 2, 3, 4, 5, 7, 8, 9, 15, 16, 17, 24, 31, 32, 33,
        48, 63, 64, 65, 96, 127, 128, 129, 192, 255, 256};
    for (int n : sizes) {
      BigInteger a = randomMag(rng, n);
      BigInteger b = randomMag(rng, Math.max(1, (n + 1) / 2));
      verifyTriple(a, b, "w36:limb" + n);
    }
    // Edges: zero, one, word tops, exact-limb tops, both signs via pack API.
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);
    BigInteger[] edges = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        magOf(-1L), magOf(-1L).negate(), magOf(0L, 1L), magOf(-1L, -1L)};
    for (int i = 0; i < edges.length; i++) {
      BigInteger a = edges[i];
      BigInteger b = edges[(i + 1) % edges.length];
      Con ca = BigNatOps.packInteger(f, a, IS, IP, IN);
      Con cb = BigNatOps.packInteger(f, b, IS, IP, IN);
      check("w36:edge-mul[" + i + "]",
          BigNatOps.integerMul(f, ca, cb, IS, IP, IN)
              && decodeCon((Con) f.r[0]).equals(a.multiply(b)),
          "a=" + a + " b=" + b);
      byte[] show = BigNatOps.integerToStringBytes(ca);
      byte[] want = a.toString().getBytes(StandardCharsets.US_ASCII);
      check("w36:edge-show[" + i + "]",
          show != null && Arrays.equals(show, want), "a=" + a);
    }
  }

  private static BigInteger decodeCon(Con c) {
    if (c.info == IS) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    if (c.info == IP) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    }
    if (c.info == IN) {
      return BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0).negate();
    }
    throw new AssertionError("unexpected Info: " + c.info);
  }

  private static BigInteger[] refFloor(BigInteger a, BigInteger b) {
    BigInteger[] qr = a.divideAndRemainder(b);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (r.signum() != 0 && ((r.signum() < 0) != (b.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(b);
    }
    return new BigInteger[] {q, r};
  }

  private static void checkBigNatQuotRem() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);
    Random rng = new Random(0x36B6DL);
    int[] sizes = {3, 40, 100};
    for (int n : sizes) {
      BigInteger a = randomMag(rng, n);
      BigInteger b = randomMag(rng, Math.max(1, n / 3)).add(BigInteger.ONE);
      BigInteger[] tExp = a.divideAndRemainder(b);
      BigInteger[] fExp = refFloor(a, b);
      Con ca = BigNatOps.packInteger(f, a, IS, IP, IN);
      Con cb = BigNatOps.packInteger(f, b, IS, IP, IN);
      String tag = "w36:qr" + n;
      check(tag + ":quot",
          BigNatOps.integerQuot(f, ca, cb, IS, IP, IN)
              && decodeCon((Con) f.r[0]).equals(tExp[0]),
          "a=" + a.bitLength() + "b");
      check(tag + ":rem",
          BigNatOps.integerRem(f, ca, cb, IS, IP, IN)
              && decodeCon((Con) f.r[0]).equals(tExp[1]),
          "a=" + a.bitLength() + "b");
      check(tag + ":div",
          BigNatOps.integerDiv(f, ca, cb, IS, IP, IN)
              && decodeCon((Con) f.r[0]).equals(fExp[0]),
          "a=" + a.bitLength() + "b");
      check(tag + ":mod",
          BigNatOps.integerMod(f, ca, cb, IS, IP, IN)
              && decodeCon((Con) f.r[0]).equals(fExp[1]),
          "a=" + a.bitLength() + "b");
      check(tag + ":quotRem",
          BigNatOps.integerQuotRem(f, ca, cb, IS, IP, IN)
              && decodeCon((Con) f.r[0]).equals(tExp[0])
              && decodeCon((Con) f.r[1]).equals(tExp[1]),
          "a=" + a.bitLength() + "b");
      check(tag + ":divMod",
          BigNatOps.integerDivMod(f, ca, cb, IS, IP, IN)
              && decodeCon((Con) f.r[0]).equals(fExp[0])
              && decodeCon((Con) f.r[1]).equals(fExp[1]),
          "a=" + a.bitLength() + "b");
    }
  }

  private static void checkCrossoverBoundaries() {
    Random rng = new Random(0xC0B1AL);
    // 64x16 rides BigInteger (both >= 16); 64x15 stays on the pure leg.
    BigInteger a64 = randomMag(rng, 64);
    BigInteger b16 = randomMag(rng, 16);
    BigInteger b15 = randomMag(rng, 15);
    long[] la64 = toLimbs(a64, 64);
    check("w36:x-mul64x16",
        limbsToBig(BigNatOps.mulLimbs(la64, 64, toLimbs(b16, 16), 16), 80)
            .equals(a64.multiply(b16)),
        "64x16");
    check("w36:x-mul64x15",
        limbsToBig(BigNatOps.mulLimbs(la64, 64, toLimbs(b15, 15), 15), 79)
            .equals(a64.multiply(b15)),
        "64x15");
    BigInteger a65 = randomMag(rng, 65);
    check("w36:x-mul65x65",
        limbsToBig(BigNatOps.mulLimbs(toLimbs(a65, 65), 65, toLimbs(a65, 65), 65), 130)
            .equals(a65.multiply(a65)),
        "65x65");
    BigInteger a31 = randomMag(rng, 31);
    check("w36:x-mul31",
        limbsToBig(
                BigNatOps.mulLimbs(toLimbs(a31, 31), 31, toLimbs(a31, 31), 31), 62)
            .equals(a31.multiply(a31)),
        "31x31");
    // Square crossover: 32 rides BigInteger, 31 stays pure.
    BigInteger a32 = randomMag(rng, 32);
    check("w36:x-sqr32",
        limbsToBig(BigNatOps.sqrLimbs(toLimbs(a32, 32), 32), 64).equals(a32.multiply(a32)),
        "sqr32");
    check("w36:x-sqr31",
        limbsToBig(BigNatOps.sqrLimbs(toLimbs(a31, 31), 31), 62).equals(a31.multiply(a31)),
        "sqr31");
    // Division: 256/33 rides BigInteger (nNum > 64); 64/33 stays on Knuth-D.
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 22, false);
    BigInteger n256 = randomMag(rng, 256);
    BigInteger d33 = randomMag(rng, 33).add(BigInteger.ONE);
    Con cn = BigNatOps.packInteger(f, n256, IS, IP, IN);
    Con cd = BigNatOps.packInteger(f, d33, IS, IP, IN);
    BigInteger[] e256 = n256.divideAndRemainder(d33);
    check("w36:x-qr256",
        BigNatOps.integerQuotRem(f, cn, cd, IS, IP, IN)
            && decodeCon((Con) f.r[0]).equals(e256[0])
            && decodeCon((Con) f.r[1]).equals(e256[1]),
        "256/33");
    BigInteger n64 = randomMag(rng, 64);
    Con cn64 = BigNatOps.packInteger(f, n64, IS, IP, IN);
    BigInteger[] e64 = n64.divideAndRemainder(d33);
    check("w36:x-qr64",
        BigNatOps.integerQuotRem(f, cn64, cd, IS, IP, IN)
            && decodeCon((Con) f.r[0]).equals(e64[0])
            && decodeCon((Con) f.r[1]).equals(e64[1]),
        "64/33");
    // Karatsuba zone agrees with schoolbook directly at 40 limbs.
    BigInteger a40 = randomMag(rng, 40);
    long[] la40 = toLimbs(a40, 40);
    long[] k40 = BigNatOps.mulLimbsKaratsuba(la40, 40, la40, 40);
    long[] s40 = BigNatOps.mulLimbsSchoolbook(la40, 40, la40, 40);
    check("w36:x-karatsuba40",
        limbsToBig(k40, k40.length).equals(a40.multiply(a40))
            && Arrays.equals(
                Arrays.copyOf(k40, effLen(k40, k40.length)),
                Arrays.copyOf(s40, effLen(s40, s40.length))),
        "k40");
    // Toom-3 agrees at 70 limbs.
    BigInteger a70 = randomMag(rng, 70);
    long[] la70 = toLimbs(a70, 70);
    long[] t70 = BigNatOps.mulLimbsToom3(la70, 70, la70, 70);
    check("w36:x-toom70",
        limbsToBig(t70, t70.length).equals(a70.multiply(a70)), "t70");
  }

  // ------------------------------------------------------------ BigNat bench

  private static void checkBigNatBeforeAfter() {
    Random rng = new Random(0xBEF0L);
    // mul40: old >= 32 BigInteger leg (with endian-exact conversions, as the
    // pre-W69 dispatcher ran it) vs the pure Karatsuba leg.
    BigInteger x = randomMag(rng, 40);
    BigInteger y = randomMag(rng, 40);
    BigInteger expectMul = x.multiply(y);
    long[] lx = toLimbs(x, 40);
    long[] ly = toLimbs(y, 40);
    Runnable mulBefore =
        () -> {
          BigInteger px = BigNatOps.toBigInteger(BigNatOps.fromBigInteger(x));
          BigInteger py = BigNatOps.toBigInteger(BigNatOps.fromBigInteger(y));
          if (!px.multiply(py).equals(expectMul)) {
            throw new AssertionError("w36 mul before-leg mismatch");
          }
        };
    Runnable mulAfter =
        () -> {
          long[] p = BigNatOps.mulLimbs(lx, 40, ly, 40);
          if (!limbsToBig(p, p.length).equals(expectMul)) {
            throw new AssertionError("w36 mul fast-leg mismatch");
          }
        };
    for (int i = 0; i < 2_000; i++) {
      mulBefore.run();
      mulAfter.run();
    }
    double mulBeforeNs = timeNsPerOp(mulBefore, mulBefore, 1_000);
    double mulAfterNs = timeNsPerOp(mulAfter, mulAfter, 1_000);
    System.out.println("w36: mul40 before ns/op=" + mulBeforeNs);
    System.out.println("w36: mul40 after ns/op=" + mulAfterNs);
    check("w36:bench-mul-sane",
        mulBeforeNs > 0.0 && mulAfterNs > 0.0
            && mulBeforeNs < 10_000_000.0 && mulAfterNs < 10_000_000.0,
        "before=" + mulBeforeNs + " after=" + mulAfterNs);
    // show100: BigInteger.toString vs the limb-direct divide-and-conquer leg.
    BigInteger z = randomMag(rng, 100);
    String expectShow = z.toString();
    byte[] zBe = z.toByteArray();
    int zStart = zBe.length > 0 && zBe[0] == 0 ? 1 : 0;
    byte[] zMag = Arrays.copyOfRange(zBe, zStart, zBe.length);
    Runnable showBefore =
        () -> {
          if (!new BigInteger(1, zMag).toString().equals(expectShow)) {
            throw new AssertionError("w36 show before-leg mismatch");
          }
        };
    long[] lz = toLimbs(z, 100);
    Runnable showAfter =
        () -> {
          if (!BigNatOps.decimalStringFromMag(Arrays.copyOf(lz, 100)).equals(expectShow)) {
            throw new AssertionError("w36 show fast-leg mismatch");
          }
        };
    for (int i = 0; i < 500; i++) {
      showBefore.run();
      showAfter.run();
    }
    double showBeforeNs = timeNsPerOp(showBefore, showBefore, 500);
    double showAfterNs = timeNsPerOp(showAfter, showAfter, 500);
    System.out.println("w36: show100 before ns/op=" + showBeforeNs);
    System.out.println("w36: show100 after ns/op=" + showAfterNs);
    check("w36:bench-show-sane",
        showBeforeNs > 0.0 && showAfterNs > 0.0
            && showBeforeNs < 100_000_000.0 && showAfterNs < 100_000_000.0,
        "before=" + showBeforeNs + " after=" + showAfterNs);
  }

  // ------------------------------------------------------- MVar: uncontended

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("w36:" + name + "-joins", !t.isAlive(), "thread alive after 120s");
  }

  private static void checkMVarUncontendedCodes() {
    Fiber f = bareFiber();
    MVar mv = new MVar();
    check("w36:mvar-empty0", mv.isEmpty(), "");
    Integer tok = Integer.valueOf(7);
    check("w36:mvar-put1", mv.tryPutDirect(f, tok) == 1L, "");
    check("w36:mvar-full", !mv.isEmpty(), "");
    mv.tryTake(f);
    check("w36:mvar-take-rc", f.w[0] == 1L, "w0=" + f.w[0]);
    check("w36:mvar-take-val", tok.equals(f.r[0]), "r0=" + f.r[0]);
    check("w36:mvar-empty1", mv.isEmpty(), "");
    mv.tryTake(f);
    check("w36:mvar-take-empty", f.w[0] == 0L, "w0=" + f.w[0]);
    Integer a = Integer.valueOf(11);
    Integer b = Integer.valueOf(22);
    check("w36:mvar-put-a", mv.tryPutDirect(f, a) == 1L, "");
    mv.tryTake(f);
    check("w36:mvar-take-a", f.w[0] == 1L && a.equals(f.r[0]), "r0=" + f.r[0]);
    check("w36:mvar-put-b", mv.tryPutDirect(f, b) == 1L, "");
    mv.tryTake(f);
    check("w36:mvar-take-b", f.w[0] == 1L && b.equals(f.r[0]), "r0=" + f.r[0]);
    check("w36:mvar-empty2", mv.isEmpty(), "");
  }

  /** Two threads hand one counter back and forth; every handoff adds one. */
  private static void checkMVarRelay() throws InterruptedException {
    final MVar mv = new MVar();
    final int rounds = 3_000;
    final AtomicReference<Throwable> err = new AtomicReference<>();
    Fiber seed = bareFiber();
    if (mv.tryPutDirect(seed, Integer.valueOf(0)) != 1L) {
      throw new AssertionError("w36 relay seed failed");
    }
    Runnable leg =
        () -> {
          try {
            Fiber f = bareFiber();
            for (int i = 0; i < rounds; i++) {
              for (;;) {
                mv.tryTake(f);
                if (f.w[0] == 1L) {
                  break;
                }
                Thread.yield();
              }
              int v = ((Integer) f.r[0]).intValue();
              while (mv.tryPutDirect(f, Integer.valueOf(v + 1)) != 1L) {
                Thread.yield();
              }
            }
          } catch (Throwable t) {
            err.compareAndSet(null, t);
          }
        };
    Thread t0 = new Thread(leg, "w36-relay0");
    Thread t1 = new Thread(leg, "w36-relay1");
    t0.start();
    t1.start();
    joinGuarded(t0, "relay0");
    joinGuarded(t1, "relay1");
    check("w36:relay-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    Fiber drain = bareFiber();
    mv.tryTake(drain);
    if (drain.w[0] != 1L) {
      throw new AssertionError("w36 relay drain failed");
    }
    check("w36:relay-total", ((Integer) drain.r[0]).intValue() == 2 * rounds,
        "v=" + drain.r[0]);
    check("w36:relay-empty", mv.isEmpty(), "");
  }

  /** Two producers, one consumer: every value delivered exactly once. */
  private static void checkMVarFanIn() throws InterruptedException {
    final MVar mv = new MVar();
    final int perProducer = 1_000;
    final List<Integer> received = Collections.synchronizedList(new ArrayList<>(2 * perProducer));
    final AtomicReference<Throwable> err = new AtomicReference<>();
    final CountDownLatch gate = new CountDownLatch(1);
    Thread p0 =
        new Thread(
            () -> {
              try {
                gate.await();
                Fiber f = bareFiber();
                for (int i = 0; i < perProducer; i++) {
                  while (mv.tryPutDirect(f, Integer.valueOf(i)) != 1L) {
                    Thread.yield();
                  }
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "w36-fan-p0");
    Thread p1 =
        new Thread(
            () -> {
              try {
                gate.await();
                Fiber f = bareFiber();
                for (int i = 0; i < perProducer; i++) {
                  while (mv.tryPutDirect(f, Integer.valueOf(10_000 + i)) != 1L) {
                    Thread.yield();
                  }
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "w36-fan-p1");
    Thread c =
        new Thread(
            () -> {
              try {
                gate.await();
                Fiber f = bareFiber();
                for (int i = 0; i < 2 * perProducer; i++) {
                  for (;;) {
                    mv.tryTake(f);
                    if (f.w[0] == 1L) {
                      break;
                    }
                    Thread.yield();
                  }
                  received.add((Integer) f.r[0]);
                }
              } catch (Throwable t) {
                err.compareAndSet(null, t);
              }
            },
            "w36-fan-c");
    p0.start();
    p1.start();
    c.start();
    gate.countDown();
    joinGuarded(p0, "fan-p0");
    joinGuarded(p1, "fan-p1");
    joinGuarded(c, "fan-c");
    check("w36:fan-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("w36:fan-count", received.size() == 2 * perProducer, "got=" + received.size());
    long sum = 0L;
    for (int v : received) {
      sum += v;
    }
    long expect = 0L;
    for (int i = 0; i < perProducer; i++) {
      expect += i + (10_000 + i);
    }
    check("w36:fan-sum", sum == expect, "sum=" + sum + " expect=" + expect);
    check("w36:fan-empty", mv.isEmpty(), "");
  }

  // ------------------------------------------------------------- STM: reuse

  private static void checkStmPooledReuse() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar tv = Stm.newTVar(0, StmTxn.NO_TRACE);
    StmTxn t1 = StmTxn.acquire(f, StmTxn.NO_TRACE);
    t1.write(tv, Integer.valueOf(41));
    check("w36:pool-commit1", t1.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
    StmTxn t2 = StmTxn.acquire(f, StmTxn.NO_TRACE);
    // The finished root is stashed in the fiber pool and handed back.
    check("w36:pool-reused", t2 == t1, "t2=" + t2 + " t1=" + t1);
    check("w36:pool-readback", Integer.valueOf(41).equals(t2.read(tv)), "");
    t2.write(tv, Integer.valueOf(42));
    check("w36:pool-commit2", t2.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
    StmTxn audit = StmTxn.acquire(f, StmTxn.NO_TRACE);
    check("w36:pool-audit", Integer.valueOf(42).equals(audit.read(tv)), "");
    check("w36:pool-audit-commit", audit.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
  }

  private static void checkStmSingleBlindWrite() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar tv = Stm.newTVar("old", StmTxn.NO_TRACE);
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.write(tv, "new");
    // Read-your-write inside the same transaction.
    check("w36:blind-ryw", "new".equals(txn.read(tv)), "");
    check("w36:blind-commit", txn.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
    StmTxn audit = new StmTxn(StmTxn.NO_TRACE);
    check("w36:blind-value", "new".equals(audit.read(tv)), "");
    check("w36:blind-audit", audit.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
  }

  /** Two threads increment one TVar 2000 times each; the total is exact. */
  private static void checkStmConservation() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final Scheduler sched = new Scheduler(1);
    final TVar tv = Stm.newTVar(Long.valueOf(0L), StmTxn.NO_TRACE);
    final int threads = 2;
    final int moves = 2_000;
    final AtomicReference<Throwable> err = new AtomicReference<>();
    final CountDownLatch gate = new CountDownLatch(1);
    List<Thread> workers = new ArrayList<>();
    for (int ti = 0; ti < threads; ti++) {
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = sched.newFiber(0);
                  for (int m = 0; m < moves; m++) {
                    for (;;) {
                      StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
                      long v = ((Long) txn.read(tv)).longValue();
                      txn.write(tv, Long.valueOf(v + 1));
                      StmTxn.Outcome o = txn.finish(f, false);
                      if (o == StmTxn.Outcome.COMMITTED) {
                        break;
                      }
                      if (o != StmTxn.Outcome.ABORTED && o != StmTxn.Outcome.CONFLICT) {
                        throw new AssertionError("unexpected STM outcome: " + o);
                      }
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "w36-cons" + ti);
      workers.add(t);
    }
    for (Thread t : workers) {
      t.start();
    }
    gate.countDown();
    for (Thread t : workers) {
      joinGuarded(t, "cons-" + t.getName());
    }
    check("w36:cons-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    Fiber reader = sched.newFiber(0);
    StmTxn audit = new StmTxn(StmTxn.NO_TRACE);
    long total = ((Long) audit.read(tv)).longValue();
    check("w36:cons-total", total == (long) threads * moves, "total=" + total);
    check("w36:cons-audit", audit.finish(reader, false) == StmTxn.Outcome.COMMITTED, "");
  }

  private static void checkStmRetryWake() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    Scheduler sched = new Scheduler(1);
    TVar a = Stm.newTVar(0, trace);
    Fiber f = sched.newFiber(0);
    StmTxn txn = new StmTxn(trace);
    txn.read(a);
    check("w36:retry-parks", txn.finish(f, true) == StmTxn.Outcome.RETRY, "f=" + f.state);
    check("w36:retry-blocked", f.state == FiberState.BLOCKED, "state=" + f.state);
    Fiber w = sched.newFiber(0);
    StmTxn txn2 = new StmTxn(trace);
    txn2.write(a, 1);
    check("w36:retry-commit", txn2.finish(w, false) == StmTxn.Outcome.COMMITTED, trace.toString());
    sched.caps.get(0).drainInbox();
    check("w36:retry-ready",
        f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state);
  }

  private static void checkStmFlatAndGeneral() {
    RtsSwitchPoints.resetForTests();
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    TVar[] five = new TVar[5];
    for (int i = 0; i < five.length; i++) {
      five[i] = Stm.newTVar(0, StmTxn.NO_TRACE);
    }
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    for (int i = 0; i < five.length; i++) {
      txn.read(five[i]);
      txn.write(five[i], Integer.valueOf(300 + i));
    }
    check("w36:flat5-commits", txn.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
    StmTxn audit = new StmTxn(StmTxn.NO_TRACE);
    for (int i = 0; i < five.length; i++) {
      check("w36:flat5-value[" + i + "]",
          Integer.valueOf(300 + i).equals(audit.read(five[i])), "");
    }
    check("w36:flat5-audit", audit.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
    TVar[] nine = new TVar[9];
    for (int i = 0; i < nine.length; i++) {
      nine[i] = Stm.newTVar(0, StmTxn.NO_TRACE);
    }
    StmTxn txn9 = new StmTxn(StmTxn.NO_TRACE);
    for (int i = 0; i < nine.length; i++) {
      txn9.read(nine[i]);
      txn9.write(nine[i], Integer.valueOf(400 + i));
    }
    check("w36:general9-commits", txn9.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
    StmTxn audit9 = new StmTxn(StmTxn.NO_TRACE);
    for (int i : new int[] {0, 4, 8}) {
      check("w36:general9-value[" + i + "]",
          Integer.valueOf(400 + i).equals(audit9.read(nine[i])), "");
    }
    check("w36:general9-audit", audit9.finish(f, false) == StmTxn.Outcome.COMMITTED, "");
  }

  // ------------------------------------------------------------ STM timings

  private static void checkStmTimings() {
    RtsSwitchPoints.resetForTests();
    final Scheduler sched = new Scheduler(1);
    final TVar tv = Stm.newTVar(0, StmTxn.NO_TRACE);
    final Fiber fs = sched.newFiber(0);
    final long[] counter = {0L};
    double stmNs =
        timeNsPerOp(
            () -> {
              for (int i = 0; i < 500; i++) {
                StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
                txn.write(tv, Long.valueOf(i));
                txn.finish(fs, false);
              }
            },
            () -> {
              StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
              txn.write(tv, Long.valueOf(counter[0]++));
              txn.finish(fs, false);
            },
            5_000);
    System.out.println("w36: stm single-write commit ns/op=" + stmNs);
    check("w36:time-stm", stmNs > 0.0 && stmNs < 1_000_000.0, "ns/op=" + stmNs);
    final MVar mv = new MVar();
    final Fiber f = bareFiber();
    final Integer tok = Integer.valueOf(7);
    double mvarNs =
        timeNsPerOp(
            () -> {
              for (int i = 0; i < 1_000; i++) {
                while (mv.tryPutDirect(f, tok) != 1L) {
                  Thread.yield();
                }
                mv.tryTake(f);
              }
            },
            () -> {
              while (mv.tryPutDirect(f, tok) != 1L) {
                Thread.yield();
              }
              mv.tryTake(f);
            },
            20_000);
    System.out.println("w36: mvar round-trip ns/op=" + mvarNs);
    check("w36:time-mvar", mvarNs > 0.0 && mvarNs < 1_000_000.0, "ns/op=" + mvarNs);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    passed = 0;
    checkUnwindTopsInit();
    checkCatchOnTopFast();
    checkCatchUnderMasksFast();
    checkNestedCatchInnerWins();
    checkCatchCompiledFast();
    checkInterveningUpdatePublishRaise();
    checkOverflowRevertsBlackhole();
    checkStaleTopDeclinesExact();
    checkAsyncThrowToMasked();
    checkUnwindBeforeAfter();
    checkBigNatDifferential();
    checkBigNatQuotRem();
    checkCrossoverBoundaries();
    checkBigNatBeforeAfter();
    checkMVarUncontendedCodes();
    checkMVarRelay();
    checkMVarFanIn();
    checkStmPooledReuse();
    checkStmSingleBlindWrite();
    checkStmConservation();
    checkStmRetryWake();
    checkStmFlatAndGeneral();
    checkStmTimings();
    check("w36:count", passed >= 250, "only " + passed + " checks");
    System.out.println("PASS Wave36RtsUnwindBigNatFastCheck (" + passed + " checks)");
  }
}
