// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Lane 39 (P2, Class M) deterministic JDK 25 catch-unwind stress and
 * correctness check for {@code jvm-performance/perf-unwind}.
 *
 * <p>Builds directly with {@code javac}/{@code java} on PATH (no build-tool
 * lock contention) and verifies the catch-frame / stack-unwind
 * implementation (from {@code 462fb0ec2}):
 *
 * <ul>
 *   <li>Deep nested {@code catch} + {@code mask} + {@code bracket} +
 *   {@code onException} unwinding at depths 10, 100, 1000 and 5000 with the
 *   O(1) catch-frame jump: zero Java {@code StackOverflowError}, exact
 *   mask-state restoration, and exact update-frame black-hole cleanup.</li>
 *   <li>Async {@code throwTo} delivery during deep catch unwinding
 *   (masked defers while a sync raise wins; unmasked delivers through a
 *   1000-frame deep catch).</li>
 * </ul>
 *
 * <p>Every leg prints {@code ok <marker>}; the final tally line reports
 * {@code PerfCatchUnwindStressCheck: N/N legs green}. A leg failure throws
 * and the process exits non-zero with a {@code FAIL} line. CLI modes:
 * no arguments run the full suite; {@code uncaught} replays an uncaught
 * raise (stderr diagnostic, exit 1); {@code corrupt} replays the
 * corrupt-frame fail-closed legs; any other argument list is refused with
 * exit code 2 and a usage message instead of running a degenerate
 * configuration.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/foundation/test_perf_unwind_stress_triad.py}):
 *
 * <ul>
 *   <li>regression: the newly pinned O(1) coverage this lane adds —
 *   {@code unwind-pure-depth-5000-fast} (5000 pure frames bulk-skipped by
 *   one zero-update jump), {@code unwind-nested-singleseg-depth-5000-fast}
 *   (the O(1) decision does not scan 5000 tracked catches), {@code
 *   diff-fast-agrees} / {@code diff-slow-agrees} (kill-switch differential:
 *   fast == slow bit for bit), and {@code
 *   unwind-bracket-depth-5000-blackholes} (5000-fold black-hole publication
 *   exactness). Natural stacks past INITIAL_STACK spill into a new segment
 *   by design, where the documented segmented bail takes the exact slow
 *   path ({@code -slow-bail} legs); single-segment stacks take the O(1)
 *   jump ({@code -fast} legs).</li>
 *   <li>positive (+): valid unwinding that must stay green — pure,
 *   nested-catch, bracket (mask + update interleaving), and onException
 *   (re-raise chain) shapes at every depth, plus masked-defers and
 *   deep-delivers async legs.</li>
 *   <li>negative (-): refusals and fail-closed behaviour — {@code
 *   uncaught-fault-closed} (handler-less raise faults closed, never
 *   escapes), {@code corrupt-lazy-null-handler-refuses}, {@code
 *   corrupt-wide-refcount-refuses}, {@code
 *   corrupt-wide-wordcount-refuses}, {@code overflow-push-refuses}, the
 *   {@code uncaught} CLI mode (exit 1 with an {@code uncaught} stderr
 *   diagnostic), and malformed CLI arguments (exit 2 with a usage
 *   message).</li>
 * </ul>
 */
public final class PerfCatchUnwindStressCheck {
  private PerfCatchUnwindStressCheck() {}

  private static int passed;

  private static void ok(String marker) {
    System.out.println("ok " + marker);
    passed++;
  }

  private static void fail(String marker, String detail) {
    System.out.println("FAIL " + marker + ": " + detail);
    throw new AssertionError("FAIL " + marker + ": " + detail);
  }

  private static void check(String marker, boolean cond, String detail) {
    if (!cond) {
      fail(marker, detail);
    }
    ok(marker);
  }

  /** Stress depths: shallow nesting through stack-crushing depth. */
  private static final int[] DEPTHS = {10, 100, 1000, 5000};

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** Scheduler fiber detached from the run queue (masked-async leg only). */
  private static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    return f;
  }

  // ------------------------------------------------------------ unwind Code

  /** Handler that records the delivered value and finishes. */
  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "perf39-handler", 0, 0, 0, 0);
    Object got;
    int calls;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Handler modelling onException: logs the entry mask, then re-raises. */
  private static final class Reraiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "perf39-reraise", 0, 0, 0, 0);
    final List<Integer> entryMasks = new ArrayList<>();
    int calls;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      entryMasks.add(Integer.valueOf(f.mask));
      return f.raiseUser(f.r[0]);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Raises a fixed payload via raiseUser. */
  private static final class Raiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "perf39-raiser", 0, 0, 0, 0);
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
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "perf39-filler", 0, 0, 0, 0);

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("perf39 filler ran on the raise path");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final Filler SHARED_FILLER = new Filler();

  /** Thunk body with a THUNK Info (never runs in these tests). */
  private static final class ThunkBody extends Code {
    private final Info self = Info.thunk(this, 0, "perf39-thunk");

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("perf39 thunk body ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Enter a fixed thunk (re-raise probe after publishRaise). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "perf39-enter", 0, 0, 0, 0);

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
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "perf39-looper", 0, 0, 0, 0);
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
      throw new AssertionError("perf39 filler reserve failed: " + f.faultMessage());
    }
    Info filler = SHARED_FILLER.self();
    for (int i = 0; i < n; i++) {
      f.pushInfo(filler);
    }
  }

  // --------------------------------- positive: deep pure-frame O(1) unwind

  private static void checkPureDepth(int depth) {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("unwind-pure-depth-" + depth + "-push", CatchFrame.push(f, h.self(), Abi.UNMASKED),
        "reserve failed at depth " + depth);
    pushFillers(f, depth);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    String tag = "unwind-pure-depth-" + depth;
    check(tag + "-done", st == Abi.DONE, "st=" + st);
    check(tag + "-got", h.got == payload && h.calls == 1,
        "got=" + h.got + " calls=" + h.calls);
    // Pinned native rule (Exception.cmm:579-620): the handler runs masked
    // at least interruptibly, whatever the raise-site mask was.
    check(tag + "-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check(tag + "-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // The O(1) verdict: exactly one zero-update direct consumption proves
    // the deep pure prefix was bulk-skipped, not walked frame by frame.
    check(tag + "-fast", f.unwindZeroUpdateFast == 1L, "fast=" + f.unwindZeroUpdateFast);
    check(tag + "-jumps", f.unwindFastJumps >= 1L, "jumps=" + f.unwindFastJumps);
  }

  // ------------------------- positive: deep nested-catch exactness at scale

  private static void checkNestedDepth(int depth) {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler[] handlers = new RecordingHandler[depth];
    int[] savedMasks =
        {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int i = 0; i < depth; i++) {
      handlers[i] = new RecordingHandler();
      if (!CatchFrame.push(f, handlers[i].self(), savedMasks[i % savedMasks.length])) {
        throw new AssertionError("perf39 nested catch reserve failed at level " + i);
      }
    }
    // A pure prefix above the innermost catch: the unwind must stop at the
    // nearest enclosing catch with zero Java recursion, however deep the
    // nesting below it is.
    pushFillers(f, 64);
    // Production geometry: incremental pushes spill past INITIAL_STACK into
    // a new segment, so deep natural stacks are multi-segment. The O(1)
    // verdict fires exactly on single-segment stacks (the documented
    // unwindRangeFast bail); multi-segment stacks take the exact slow path.
    boolean singleSegment = f.isTopSegmentOnly();
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    String tag = "unwind-nested-depth-" + depth;
    check(tag + "-done", st == Abi.DONE, "st=" + st);
    for (int i = 0; i < depth - 1; i++) {
      if (handlers[i].calls != 0) {
        fail(tag + "-outer-quiet", "handler " + i + " ran calls=" + handlers[i].calls);
      }
    }
    ok(tag + "-outer-quiet");
    check(tag + "-got", handlers[depth - 1].got == payload && handlers[depth - 1].calls == 1,
        "got=" + handlers[depth - 1].got + " calls=" + handlers[depth - 1].calls);
    check(tag + "-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check(tag + "-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    if (singleSegment) {
      check(tag + "-fast", f.unwindZeroUpdateFast == 1L, "fast=" + f.unwindZeroUpdateFast);
      check(tag + "-jumps", f.unwindFastJumps >= 1L, "jumps=" + f.unwindFastJumps);
    } else {
      // Documented segmented-stack bail: the exact frame-by-frame walk ran
      // instead (proven exact by the legs above), never a fast verdict.
      check(tag + "-slow-bail", f.unwindZeroUpdateFast == 0L,
          "fast=" + f.unwindZeroUpdateFast);
    }
  }

  // ------------- positive: deep nested-catch O(1) jump on one segment
  //
  // A single bulk reserve grows the banks past INITIAL_STACK (growth, never
  // a spill), so the whole depth stays on one segment — the production
  // shape of a fiber whose banks already grew (banks never shrink). This
  // proves the O(1) decision itself does not degrade with 5000 live
  // catches tracked: the verdict stops at the tracked nearest catch
  // without scanning the 4999 entries below it.

  private static void checkNestedSingleSegment(int depth) {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    if (!f.reserve(0, 3 * depth + 128)) {
      throw new AssertionError("perf39 nested singleseg pregrow failed");
    }
    RecordingHandler[] handlers = new RecordingHandler[depth];
    for (int i = 0; i < depth; i++) {
      handlers[i] = new RecordingHandler();
      if (!CatchFrame.push(f, handlers[i].self(), Abi.UNMASKED)) {
        throw new AssertionError("perf39 nested singleseg push failed at level " + i);
      }
    }
    pushFillers(f, 64);
    String tag = "unwind-nested-singleseg-depth-" + depth;
    check(tag + "-single", f.isTopSegmentOnly(), "spilled despite pregrow");
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    check(tag + "-done", st == Abi.DONE, "st=" + st);
    for (int i = 0; i < depth - 1; i++) {
      if (handlers[i].calls != 0) {
        fail(tag + "-outer-quiet", "handler " + i + " ran calls=" + handlers[i].calls);
      }
    }
    ok(tag + "-outer-quiet");
    check(tag + "-got", handlers[depth - 1].got == payload && handlers[depth - 1].calls == 1,
        "got=" + handlers[depth - 1].got + " calls=" + handlers[depth - 1].calls);
    check(tag + "-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check(tag + "-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // The headline O(1) proof at scale: one zero-update consumption jumps
    // the whole deep pure prefix, whatever the tracked-catch depth below.
    check(tag + "-fast", f.unwindZeroUpdateFast == 1L, "fast=" + f.unwindZeroUpdateFast);
    check(tag + "-jumps", f.unwindFastJumps >= 1L, "jumps=" + f.unwindFastJumps);
  }

  // ---------------- positive: deep bracket (mask + update interleaving) exact

  private static void checkBracketDepth(int depth) {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("unwind-bracket-depth-" + depth + "-push",
        CatchFrame.push(f, h.self(), Abi.UNMASKED), "reserve failed at depth " + depth);
    int[] cycle = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    Thunk[] thunks = new Thunk[depth];
    int mask = Abi.UNMASKED;
    for (int i = 0; i < depth; i++) {
      if (!MaskFrame.push(f, mask)) {
        throw new AssertionError("perf39 bracket mask reserve failed at level " + i);
      }
      mask = cycle[(i + 1) % cycle.length];
      f.mask = mask;
      Thunk t = new Thunk(new ThunkBody().self());
      if (!t.tryClaimForTest()) {
        throw new AssertionError("perf39 bracket claim failed at level " + i);
      }
      t.installUpdateFrameForTest(f);
      thunks[i] = t;
    }
    pushFillers(f, 16);
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    String tag = "unwind-bracket-depth-" + depth;
    check(tag + "-done", st == Abi.DONE, "st=" + st);
    check(tag + "-got", h.got == payload && h.calls == 1,
        "got=" + h.got + " calls=" + h.calls);
    // Sync raise publishes every live update frame with a re-raise closure:
    // the verdict must decline (live updates sit above the catch) and the
    // pre-existing walk must settle every black hole exactly.
    for (int i = 0; i < depth; i++) {
      if (thunks[i].stateAcquire() != Thunk.INDIRECTION) {
        fail(tag + "-blackholes", "thunk " + i + " state=" + thunks[i].stateAcquire());
      }
    }
    ok(tag + "-blackholes");
    // Masks pop LIFO restoring their saved values, then the handler installs
    // masked at least interruptibly (Exception.cmm:579-620).
    check(tag + "-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check(tag + "-declined", f.unwindZeroUpdateFast == 0L, "fast=" + f.unwindZeroUpdateFast);
    check(tag + "-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    // Re-forcing settles the published black hole by re-raising the same
    // payload through a fresh catch (no thunk body ever runs).
    Fiber f2 = bareFiber();
    f2.pushInfo(Stop.frame(0, 0));
    RecordingHandler h2 = new RecordingHandler();
    check(tag + "-reraise-push", CatchFrame.push(f2, h2.self(), Abi.UNMASKED), "reserve");
    f2.mask = Abi.UNMASKED;
    f2.next = new EnterThunk(thunks[0]).self();
    int st2 = Dispatcher.run(f2);
    check(tag + "-reraise", st2 == Abi.DONE && h2.got == payload,
        "st=" + st2 + " got=" + h2.got);
  }

  // ------------------- positive: deep onException re-raise chain exactness

  private static void checkOnExceptionDepth(int depth) {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler absorber = new RecordingHandler();
    if (!CatchFrame.push(f, absorber.self(), Abi.UNMASKED)) {
      throw new AssertionError("perf39 onException absorber reserve failed");
    }
    Reraiser cleanup = new Reraiser();
    for (int i = 0; i < depth - 1; i++) {
      if (!CatchFrame.push(f, cleanup.self(), Abi.UNMASKED)) {
        throw new AssertionError("perf39 onException catch reserve failed at level " + i);
      }
    }
    pushFillers(f, 16);
    // Same segment boundary as the nested leg: single-segment chains deliver
    // every re-raise through the O(1) verdict; spilled chains unwind each
    // link through the exact slow path.
    boolean singleSegment = f.isTopSegmentOnly();
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    String tag = "unwind-onexception-depth-" + depth;
    check(tag + "-done", st == Abi.DONE, "st=" + st);
    // Every cleanup ran exactly once, innermost-first (LIFO), each observing
    // the raise-context mask; the absorber finally took the payload.
    check(tag + "-chain", cleanup.calls == depth - 1, "calls=" + cleanup.calls);
    boolean masksExact = cleanup.entryMasks.size() == depth - 1;
    for (int i = 0; masksExact && i < cleanup.entryMasks.size(); i++) {
      masksExact = cleanup.entryMasks.get(i).intValue() == Abi.MASKED_INTERRUPTIBLE;
    }
    check(tag + "-masks", masksExact, "masks=" + cleanup.entryMasks.subList(0,
        Math.min(cleanup.entryMasks.size(), 8)) + "... size=" + cleanup.entryMasks.size());
    check(tag + "-absorbed", absorber.got == payload && absorber.calls == 1,
        "got=" + absorber.got + " calls=" + absorber.calls);
    check(tag + "-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
    check(tag + "-no-fault", f.faultMessage() == null, String.valueOf(f.faultMessage()));
    if (singleSegment) {
      check(tag + "-fast", f.unwindZeroUpdateFast >= 1L, "fast=" + f.unwindZeroUpdateFast);
    } else {
      check(tag + "-slow-bail", f.unwindZeroUpdateFast == 0L,
          "fast=" + f.unwindZeroUpdateFast);
    }
  }

  // ----------------- positive: async throwTo during deep catch unwinding

  private static void checkAsyncMaskedDefers() {
    Object syncPayload = new Object();
    Object asyncPayload = new Object();
    Scheduler sched = new Scheduler(1);
    Fiber f = newUnqueued(sched, 0);
    f.yieldToScheduler = false;
    AsyncHarness h = f.asyncHarness;
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler handler = new RecordingHandler();
    check("async-masked-push", CatchFrame.push(f, handler.self(), Abi.UNMASKED), "reserve");
    // Scheduler scaffold fibers carry a 64-slot limit, so this leg uses a
    // shallow default-frame prefix; depth is covered by checkAsyncDeep.
    pushFillers(f, 8);
    h.throwTo(f, new HsException(HsException.USER, asyncPayload), "perf39-async");
    check("async-masked-queued", f.hasPendingAsync(), "pending=" + f.pendingAsyncCount());
    // A synchronous raise under the mask still reaches the handler first;
    // the masked async stays queued (INV-RTS-002).
    f.next = new Raiser(syncPayload).self();
    int st = Dispatcher.run(f);
    check("async-masked-sync-first", st == Abi.DONE && handler.got == syncPayload,
        "st=" + st + " got=" + handler.got);
    check("async-masked-still-queued", f.hasPendingAsync(), "pending=" + f.pendingAsyncCount());
    check("async-masked-no-fault", f.faultMessage() == null,
        String.valueOf(f.faultMessage()));
  }

  private static void checkAsyncDeepDelivers() {
    Object asyncPayload = new Object();
    Fiber g = bareFiber();
    g.yieldToScheduler = false;
    g.asyncHarness = new AsyncHarness();
    RecordingHandler handler = new RecordingHandler();
    g.pushInfo(Stop.frame(0, 0));
    check("async-deep-push", CatchFrame.push(g, handler.self(), Abi.UNMASKED), "reserve");
    // A 1000-frame pure prefix: the queued async must unwind the whole deep
    // catch with zero Java recursion once the mask opens.
    pushFillers(g, 1000);
    g.asyncHarness.throwTo(g, new HsException(HsException.USER, asyncPayload), "perf39-deep");
    g.mask = Abi.UNMASKED;
    g.next = new LooperOnce().self();
    int st = Dispatcher.run(g);
    check("async-deep-delivers", st == Abi.DONE && handler.got == asyncPayload,
        "st=" + st + " got=" + handler.got);
    check("async-deep-drained", !g.hasPendingAsync(), "pending=" + g.pendingAsyncCount());
    check("async-deep-mask", g.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + g.mask);
    check("async-deep-no-fault", g.faultMessage() == null,
        String.valueOf(g.faultMessage()));
  }

  // ----------------------- regression: fast path == slow path, bit for bit

  private static void runSmallUnwindShape(Object payload, boolean killSwitch) {
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.self(), Abi.UNMASKED)) {
      throw new AssertionError("perf39 shape catch reserve failed");
    }
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("perf39 shape mask reserve failed");
    }
    pushFillers(f, 64);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    boolean disabled = false;
    try {
      if (killSwitch) {
        Fiber.setZeroUpdateFastDisabled(true);
        disabled = true;
      }
      int st = Dispatcher.run(f);
      if (st != Abi.DONE || h.got != payload || h.calls != 1
          || f.mask != Abi.MASKED_INTERRUPTIBLE || f.faultMessage() != null) {
        throw new AssertionError(
            "perf39 shape unwind mismatch st=" + st + " fault=" + f.faultMessage());
      }
      if (killSwitch) {
        if (f.unwindZeroUpdateFast != 0L) {
          throw new AssertionError(
              "perf39 shape took the fast path while disabled, fast="
                  + f.unwindZeroUpdateFast);
        }
        if (f.unwindFastJumps < 1L) {
          throw new AssertionError("perf39 shape expected the walk, jumps=" + f.unwindFastJumps);
        }
      } else {
        if (f.unwindZeroUpdateFast != 1L) {
          throw new AssertionError(
              "perf39 shape expected the fast path, fast=" + f.unwindZeroUpdateFast);
        }
      }
    } finally {
      if (disabled) {
        Fiber.setZeroUpdateFastDisabled(false);
      }
    }
  }

  private static void checkKillSwitchDifferential() {
    Object payload = new Object();
    runSmallUnwindShape(payload, false);
    ok("diff-fast-agrees");
    runSmallUnwindShape(payload, true);
    ok("diff-slow-agrees");
  }

  // --------------------------------- negative: uncaught raise faults closed

  private static int runUncaughtShape(Object payload) {
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    pushFillers(f, 3);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    if (st != Abi.FAULT) {
      throw new AssertionError("perf39 uncaught expected FAULT, st=" + st);
    }
    String fault = f.faultMessage();
    if (fault == null || !fault.startsWith("uncaught user")) {
      throw new AssertionError("perf39 uncaught message mismatch: " + fault);
    }
    // No handler ran (there was none to run) and the zero-update verdict
    // never fires on a handler-less stack.
    if (f.unwindZeroUpdateFast != 0L) {
      throw new AssertionError("perf39 uncaught fired fast=" + f.unwindZeroUpdateFast);
    }
    return st;
  }

  private static void checkUncaught() {
    runUncaughtShape(new Object());
    ok("uncaught-fault-closed");
  }

  // ------------------- negative: corrupt catch-frame pointers fail closed

  private static void checkCorruptPushes() {
    // A null lazy handler entry refuses before any reservation: the stack
    // depths and the raised cell are exactly as before the call.
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    int rspBefore = f.rsp;
    boolean pushed =
        CatchFrame.pushCompiledLazy2WithPop(f, null, new Object(), null, Abi.UNMASKED,
            Stop.frame(0, 0));
    check("corrupt-lazy-null-handler-refuses", !pushed && f.rsp == rspBefore
        && f.raised == null, "pushed=" + pushed + " rsp=" + f.rsp);
    // Out-of-range reference counts (above 4) fail closed with no mutation.
    rspBefore = f.rsp;
    int badRefCount = Abi.UNMASKED | (5 << 8);
    boolean pushedWide = CatchFrame.pushCompiledLazyWideWithPop(f, new Filler().self(),
        new Object(), null, null, null, 0L, 0L, badRefCount, Stop.frame(0, 0));
    check("corrupt-wide-refcount-refuses", !pushedWide && f.rsp == rspBefore
        && f.raised == null, "pushed=" + pushedWide + " rsp=" + f.rsp);
    // Out-of-range word counts (above 2) fail closed with no mutation.
    rspBefore = f.rsp;
    int badWordCount = Abi.UNMASKED | (3 << 16);
    boolean pushedWords = CatchFrame.pushCompiledLazyWideWithPop(f, new Filler().self(),
        null, null, null, null, 0L, 0L, badWordCount, Stop.frame(0, 0));
    check("corrupt-wide-wordcount-refuses", !pushedWords && f.rsp == rspBefore
        && f.raised == null, "pushed=" + pushedWords + " rsp=" + f.rsp);
    // An exhausted stack refuses the push instead of overflowing: reserve
    // fails closed with the raised cell set.
    Fiber tiny = new Fiber(100L, 8, false);
    tiny.pushInfo(Stop.frame(0, 0));
    boolean overflowed = false;
    for (int i = 0; i < 64; i++) {
      if (!CatchFrame.push(tiny, new Filler().self(), Abi.UNMASKED)) {
        overflowed = true;
        break;
      }
    }
    check("overflow-push-refuses", overflowed, "tiny stack never refused a push");
  }

  // ------------------------------------------------------------------ main

  private static void runFullSuite() {
    for (int depth : DEPTHS) {
      checkPureDepth(depth);
      checkNestedDepth(depth);
      checkBracketDepth(depth);
      checkOnExceptionDepth(depth);
    }
    // Headline O(1) proof at spill scale, on one segment (see above).
    checkNestedSingleSegment(1000);
    checkNestedSingleSegment(5000);
    checkAsyncMaskedDefers();
    checkAsyncDeepDelivers();
    checkKillSwitchDifferential();
    checkUncaught();
    checkCorruptPushes();
    System.out.println(
        "PerfCatchUnwindStressCheck: " + passed + "/" + passed + " legs green");
  }

  private static void runUncaughtDemo() {
    Object payload = new Object();
    Fiber f = bareFiber();
    f.pushInfo(Stop.frame(0, 0));
    pushFillers(f, 3);
    f.mask = Abi.UNMASKED;
    f.next = new Raiser(payload).self();
    int st = Dispatcher.run(f);
    String fault = String.valueOf(f.faultMessage());
    System.err.println("uncaught user exception: st=" + st + " fault=" + fault);
    System.exit(1);
  }

  private static void runCorruptDemo() {
    passed = 0;
    checkCorruptPushes();
    System.out.println(
        "PerfCatchUnwindStressCheck: " + passed + "/" + passed + " legs green");
  }

  public static void main(String[] args) {
    if (args.length == 1 && args[0].equals("uncaught")) {
      runUncaughtDemo();
      return;
    }
    if (args.length == 1 && args[0].equals("corrupt")) {
      runCorruptDemo();
      return;
    }
    if (args.length != 0) {
      System.err.println("usage: PerfCatchUnwindStressCheck [uncaught|corrupt]");
      System.exit(2);
    }
    passed = 0;
    runFullSuite();
  }
}
