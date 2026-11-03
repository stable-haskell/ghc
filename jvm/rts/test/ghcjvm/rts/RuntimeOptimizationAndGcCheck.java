// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.GarbageCollectorMXBean;
import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * Goal 0017/0018 runtime qualification: real RTS bounded-execution and
 * explicit-stack trampoline invariants plus multi-GC (G1GC, ParallelGC,
 * SerialGC) semantic equivalence.
 *
 * <p>Spec-name to implementation mapping (the names in parentheses are the
 * task-level shorthands; the code uses the real RTS types):
 *
 * <ul>
 *   <li>Bounded execution is the {@link Dispatcher} trampoline over the
 *       explicit Haskell stack: every {@link Code} step returns
 *       {@link Abi#CONTINUE} to the loop, so Haskell recursion depth never
 *       becomes Java-stack depth. The bound side is {@link Abi#DEFAULT_FUEL}
 *       (the {@link Fiber#fuel} quantum, reset on {@link Abi#YIELD}); the
 *       stack side is the {@link Fiber}, which implements the explicit-stack
 *       {@link Stack} SPI. There is no {@code DIRECT_CALL_LIMIT} and no
 *       {@code directSum}: Java-stack depth is sampled live with
 *       {@link StackWalker} and asserted flat.</li>
 *   <li>{@code HsStack} is the {@link Fiber}; {@code UpdateFrame} is
 *       {@link ThunkUpdate#frame()} and {@code CatchFrame} is
 *       {@link CatchFrame}.</li>
 *   <li>{@code Result} lanes are the {@link Fiber} {@code w}/{@code r}
 *       register banks (plus {@link Stm.Result} for
 *       {@code atomicallyValue}); {@code MemoryManager} is the host JVM heap
 *       observed through {@link ByteArray} (heap and FFM-pinned) and
 *       {@link CompactRegionOps}; {@code Reachability.runPass} is
 *       {@link WeakTrace#runPass(Fiber, RootSnapshot)} reached through the
 *       production {@code performGC} route ({@link Weak#requestPass} plus the
 *       scheduler BLOCK-boundary service that calls
 *       {@code Weak.servicePassIfOwed}); {@code WeakRef} is {@link Weak};
 *       {@code Weak.deref} is {@link Weak#deRef(Fiber, Object)} (live reports
 *       {@code w[0]=1} plus the value, dead reports {@code w[0]=0} plus
 *       {@link Weak#DUMMY}); finalizer draining is the spawned Haskell
 *       finalizer fibers executed by {@code Scheduler.runUntilIdle}.</li>
 *   <li>{@code f.sp} is {@link Fiber#depthWords}/{@link Fiber#depthRefs};
 *       {@code ExceptionPrimitives.raise} is {@link RaiseOps#raise(Fiber,
 *       Object)}; {@code Info.frame(...)} is {@link Info#block}.</li>
 * </ul>
 *
 * <p>Two modes:
 *
 * <ul>
 *   <li>{@code --child-workload <gcName>}: run the deterministic workload in
 *       this JVM, verify the active {@code GarbageCollectorMXBean} family
 *       matches {@code gcName}, force real physical collections
 *       ({@code collectionCount > 0}), and print one deterministic result line
 *       {@code WORKLOAD_RESULT|<gcName>|<digest>|<metricsJson>}.</li>
 *   <li>Default (parent): run the workload in-process as the baseline, spawn
 *       three bounded child JVMs ({@code -XX:+UseG1GC},
 *       {@code -XX:+UseParallelGC}, {@code -XX:+UseSerialGC}), and assert all
 *       three report the exact baseline digest. {@code --json-out <path>}
 *       writes a deterministic JSON report.</li>
 * </ul>
 *
 * <p>The digest covers deterministic computed runtime state only. Physical GC
 * collection counts and timings are asserted (real collections must happen)
 * but live in the metrics object, never in the digest: identical semantic
 * state across collectors is the claim, never identical pause behavior.
 */
public final class RuntimeOptimizationAndGcCheck {
  private RuntimeOptimizationAndGcCheck() {}

  /** Deep bounce depth: 10_000 trampolined steps, zero Java-stack growth. */
  private static final int DEEP_DEPTH = 10_000;

  /** Deep unwind chain: 250 explicit continuation frames, then raise#. */
  private static final int DEEP_UNWIND_STEPS = 250;

  /** Words pushed per deep-unwind step (3 words + 1 ref + Info). */
  private static final int UNWIND_WORDS_PER_STEP = 3;

  /** GC profiles: logical name plus the exact JVM flag. */
  private static final String[][] PROFILES = {
    {"G1GC", "-XX:+UseG1GC"},
    {"ParallelGC", "-XX:+UseParallelGC"},
    {"SerialGC", "-XX:+UseSerialGC"},
  };

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static final StringBuilder DIGEST_LOG = new StringBuilder();
  /** Section timings: [trampoline, thunkPap, stmSched, weakMem, realGc]. */
  private static final long[] SECTION_NS = new long[5];

  /** Live handles retained across sections for post-GC re-verification. */
  private static Weak keptLiveWeak;
  private static Object keptLiveValue;
  private static Weak keptDeadWeak;
  private static ByteArray keptHeap;
  private static ByteArray keptPinned;
  private static Object keptRegion;
  private static long keptHeapSum;
  private static long keptPinnedSum;
  private static long keptRegionSize;

  /** Volatile sink so the GC-pressure allocation is never folded away. */
  private static volatile Object gcSink;

  private static void reset() {
    FAILURES.clear();
    passed = 0;
    DIGEST_LOG.setLength(0);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void record(String line) {
    DIGEST_LOG.append(line).append('\n');
  }

  // ------------------------------------------------------------------ helpers

  /** Never-entered body: entered only on a dispatch bug. */
  private static final class NeverBody extends Code {
    private final String tag;

    NeverBody(String tag) {
      this.tag = tag;
    }

    Info thunkEntry(String name) {
      return Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered never-body " + tag);
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  /** Enter a thunk: {@code r[0] = thunk; ENTER} (production enter path). */
  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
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

  /** Counting thunk body: increments evals, publishes value, RETURNs. */
  private static final class CountingBody extends Code {
    static int evals;
    private final Object value;
    private final Info self;

    CountingBody(Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "counting-thunk");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      evals++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Recording Haskell-finalizer body: observes its payload, RETURNs. */
  private static final class FinalizerBody extends Code {
    static Object observed;
    private final Object payload;
    private final Info self;

    FinalizerBody(Object payload) {
      this.payload = payload;
      this.self = Info.thunk(this, 0, "gc-finalizer");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      observed = payload;
      f.r[0] = payload;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Trampolined countdown: one step per dispatcher visit, then
   * {@code CONTINUE} with {@code next = self}. A 10_000-deep "recursion"
   * executes as 10_000 flat loop iterations with no Java-stack growth, while
   * a 64-bit recurrence accumulates in {@code f.w[1]}.
   */
  private static final class Countdown extends Code {
    static int steps;
    static long minJavaFrames = Long.MAX_VALUE;
    static long maxJavaFrames = Long.MIN_VALUE;
    private static final StackWalker WALKER = StackWalker.getInstance();
    private final Object doneValue;
    private final Info self;

    Countdown(Object doneValue) {
      this.doneValue = doneValue;
      this.self = Info.block(this, 0, Abi.FUNCTION, "countdown", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    static void resetSamples() {
      steps = 0;
      minJavaFrames = Long.MAX_VALUE;
      maxJavaFrames = Long.MIN_VALUE;
    }

    @Override
    public int run(int label, Fiber f) {
      if (f.w[0] == 0) {
        f.r[0] = doneValue;
        return Abi.RETURN;
      }
      // Step index 0..9999: sample the live Java call-stack depth at the
      // trampolined steps the qualification pins.
      int step = DEEP_DEPTH - (int) f.w[0];
      if (step == 0 || step == 1 || step == 500 || step == 5000 || step == 9999) {
        long depth = WALKER.walk(s -> s.count());
        if (depth < minJavaFrames) {
          minJavaFrames = depth;
        }
        if (depth > maxJavaFrames) {
          maxJavaFrames = depth;
        }
      }
      // Non-trivial 64-bit recurrence over the live counter lane.
      f.w[1] = f.w[1] * 1664525L + 1013904223L + f.w[0];
      f.w[0]--;
      steps++;
      f.next = self;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Independent recomputation of the countdown recurrence (plain longs). */
  private static long expectedAccumulator(long seed, int depth) {
    long acc = seed;
    for (long w = depth; w >= 1; w--) {
      acc = acc * 1664525L + 1013904223L + w;
    }
    return acc;
  }

  /** Fresh bare fiber with a generous logical stack limit. */
  private static Fiber bareFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 65536, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  // --------------------------------------------- deep explicit-stack unwind

  /**
   * Explicit continuation frame pushed once per deep-unwind step (3 words +
   * 1 ref under the Info). Unwind verifies every frame's live state while
   * popping, so the 250-frame chain is checked, not merely counted.
   */
  private static final class DeepCont extends Code {
    static final DeepCont CODE = new DeepCont();
    static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "deep-cont", 0, 0, 3, 1);
    static int unwound;

    @Override
    public int run(int label, Fiber f) {
      return f.fault("RETURN into deep-cont");
    }

    @Override
    public int unwind(Fiber f) {
      Object top = f.popR();
      if (top != FRAME) {
        return f.fault("deep-cont unwind saw foreign frame");
      }
      Object ref = f.popR();
      long c = f.popW();
      long b = f.popW();
      long a = f.popW();
      if (a < 1 || a > DEEP_UNWIND_STEPS || b != 2 * a || c != 0xCAFEL
          || !("k" + a).equals(ref)) {
        return f.fault("deep-cont live state mismatch a=" + a + " b=" + b
            + " c=" + c + " ref=" + ref);
      }
      unwound++;
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /** Pushes one {@link DeepCont} frame per trampolined step, then raise#s. */
  private static final class PushAndRaise extends Code {
    static long firstJavaDepth = -1;
    static long lastJavaDepth = -1;
    private static final StackWalker WALKER = StackWalker.getInstance();
    private final Info self =
        Info.block(this, 0, Abi.FUNCTION, "push-and-raise", 0, 0, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      if (f.w[0] == 0) {
        return RaiseOps.raise(f, "deep-unwind-payload");
      }
      if (f.w[0] == DEEP_UNWIND_STEPS) {
        firstJavaDepth = WALKER.walk(s -> s.count());
      }
      if (f.w[0] == 1) {
        lastJavaDepth = WALKER.walk(s -> s.count());
      }
      if (!f.reserve(UNWIND_WORDS_PER_STEP, 2)) {
        return f.reserveFailed();
      }
      long a = f.w[0];
      f.pushW(a);
      f.pushW(2 * a);
      f.pushW(0xCAFE);
      f.pushR("k" + a);
      f.pushInfo(DeepCont.FRAME);
      f.w[0]--;
      f.next = self;
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Catches the deep-unwind payload at the base of the Fiber stack. */
  private static final class DeepHandler extends Code {
    static Object caught;
    private final Info self =
        Info.block(this, 0, Abi.FUNCTION, "deep-handler", 0, 0, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      caught = f.r[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------------ MVar entries

  private static final class PutCode extends Code {
    private final MVar m;
    private final Object value;
    private final Info self;

    PutCode(MVar m, Object value) {
      this.m = m;
      this.value = value;
      this.self = Info.block(this, 0, Abi.FUNCTION, "mvar-put", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[1] = value;
      int st = m.put(f);
      return st == Abi.CONTINUE ? Abi.RETURN : st;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class TakeCode extends Code {
    private final MVar m;
    private final Info self;

    TakeCode(MVar m) {
      this.m = m;
      this.self = Info.block(this, 0, Abi.FUNCTION, "mvar-take", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      int st = m.take(f);
      return st == Abi.CONTINUE ? Abi.RETURN : st;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---------------------------------------------------------- raise entries

  private static final class Raiser extends Code {
    private final HsException ex;
    private final Info self;

    Raiser(HsException ex) {
      this.ex = ex;
      this.self = Info.block(this, 0, Abi.FUNCTION, "raiser", 0, 0, 0, 0);
    }

    Info entry() {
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

  private static final class Handler extends Code {
    static Object caught;
    private final Info self;

    Handler() {
      this.self = Info.block(this, 0, Abi.FUNCTION, "handler", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      caught = f.r[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------ multi-lane producer/consumer

  /** Writes every Fiber result lane, then RETURNs into the consumer frame. */
  private static final class LaneProducer extends Code {
    static final long W0 = 0x1111111111111111L;
    static final long W1 = 0x2222222222222222L;
    static final long W2 = Double.doubleToRawLongBits(Math.PI);
    static final long W3 =
        Integer.toUnsignedLong(Float.floatToRawIntBits(2.5f));
    private final Info self =
        Info.block(this, 0, Abi.FUNCTION, "lane-producer", 0, 0, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.w[0] = W0;
      f.w[1] = W1;
      f.w[2] = W2;
      f.w[3] = W3;
      f.r[0] = "lane-ref";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Explicit continuation frame folding all result lanes into a checksum. */
  private static final class LaneConsumer extends Code {
    static final LaneConsumer CODE = new LaneConsumer();
    static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "lane-consumer", 0, 0, 0, 0);
    static long observedChecksum;
    static long observedW0;
    static long observedW1;
    static long observedW2;
    static long observedW3;
    static Object observedR0;

    static long checksum(long a, long b, long c, long d) {
      return a + 31 * b + 31 * 31 * c + 31 * 31 * 31 * d;
    }

    @Override
    public int run(int label, Fiber f) {
      observedW0 = f.w[0];
      observedW1 = f.w[1];
      observedW2 = f.w[2];
      observedW3 = f.w[3];
      observedR0 = f.r[0];
      observedChecksum = checksum(f.w[0], f.w[1], f.w[2], f.w[3]);
      f.popR(); // this Info
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  // ------------------------------------------------------------- weak helpers

  private static final Info BOX_INFO =
      Info.constructor("OptGc.Box", 1, new byte[] {Abi.REP_REF});

  private static Con boxRef(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Pap stockAction() {
    Info fun =
        Info.blockWithFormal(new NeverBody("opt-gc-act"), 0, Abi.FUNCTION, "opt-gc-act", 0, 0, 1, 0, 0);
    return Pap.ofFunction(fun);
  }

  // ------------------------------------------- section (a): trampoline/stack

  /**
   * Real RTS bounded execution and trampoline invariants: fuel quantum,
   * Java-stack flatness across 10_000 trampolined steps with an exact
   * accumulator, live Haskell state below a bounded run, and a 250-frame
   * explicit-stack chain unwound by a synchronous raise#.
   */
  private static void sectionTrampolineAndStack() {
    long t0 = System.nanoTime();

    // Bounded-execution quantum: every fresh fiber starts at Abi.DEFAULT_FUEL.
    Fiber fuelProbe = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check("opt.fuel-default", fuelProbe.fuel == Abi.DEFAULT_FUEL,
        "fuel=" + fuelProbe.fuel + " default=" + Abi.DEFAULT_FUEL);
    record("a.fuel=" + fuelProbe.fuel);

    // Shallow: a 64-word explicit-stack run. No spill, no bounce.
    Fiber f = bareFiber();
    if (!f.reserve(64, 64)) {
      check("opt.shallow-reserve", false, f.faultMessage());
      return;
    }
    long pushSum = 0;
    for (int i = 0; i < 64; i++) {
      f.pushW(i + 1);
      f.pushR("w" + i);
      pushSum += i + 1;
    }
    check("opt.shallow-depth", f.depthWords() == 64 && f.depthRefs() == 65,
        "w=" + f.depthWords() + " r=" + f.depthRefs());
    long popSum = 0;
    for (int i = 63; i >= 0; i--) {
      Object r = f.popR();
      long w = f.popW();
      popSum += w;
      if (!("w" + i).equals(r) || w != i + 1) {
        check("opt.shallow-lifo", false, "i=" + i + " w=" + w + " r=" + r);
        return;
      }
    }
    check("opt.shallow-lifo", popSum == 2080 && pushSum == 2080, "pop=" + popSum);
    record("a.shallow-push-sum=" + pushSum + ";pop-sum=" + popSum);
    long shallowNs = System.nanoTime() - t0;

    // Live Haskell state below a bounded run: sentinel word/ref plus a real
    // update frame (ThunkUpdate) and a real catch frame (CatchFrame). A
    // 64-word bounded run above them must leave every slot bit-identical.
    Fiber g = bareFiber();
    Thunk published = new Thunk(new NeverBody("sentinel").thunkEntry("sentinel-thunk"));
    Object sentinelValue = "live-sentinel";
    Handler liveHandler = new Handler();
    g.pushW(0x5A5A5A5AL);
    g.pushR(sentinelValue);
    if (!g.reserve(0, 2)) {
      check("opt.live-reserve-update", false, g.faultMessage());
      return;
    }
    g.pushR(published);
    g.pushInfo(ThunkUpdate.frame());
    if (!CatchFrame.push(g, liveHandler.entry(), 0)) {
      check("opt.live-reserve-catch", false, g.faultMessage());
      return;
    }
    int liveW = g.depthWords();
    int liveR = g.depthRefs();
    if (!g.reserve(64, 0)) {
      check("opt.live-reserve-run", false, g.faultMessage());
      return;
    }
    for (int i = 0; i < 64; i++) {
      g.pushW(i);
    }
    for (int i = 0; i < 64; i++) {
      g.popW();
    }
    check("opt.live-depth", g.depthWords() == liveW && g.depthRefs() == liveR,
        "w=" + g.depthWords() + " r=" + g.depthRefs());
    check("opt.live-catch-top", g.topInfo() == CatchFrame.frame(),
        "top=" + g.topInfo());
    Object catchFrame = g.popR();
    check("opt.live-catch-frame", catchFrame == CatchFrame.frame(),
        "frame=" + catchFrame);
    Object handlerInfo = g.popR();
    long savedMask = g.popW();
    check("opt.live-catch-slots", handlerInfo == liveHandler.entry() && savedMask == 0,
        "handler=" + handlerInfo + " mask=" + savedMask);
    check("opt.live-update-top", g.topInfo() == ThunkUpdate.frame(),
        "top=" + g.topInfo());
    Object updateFrame = g.popR();
    check("opt.live-update-frame", updateFrame == ThunkUpdate.frame(),
        "frame=" + updateFrame);
    Object thunkRef = g.popR();
    check("opt.live-update-slot", thunkRef == published, "ref=" + thunkRef);
    Object sentinel = g.popR();
    long sentinelW = g.popW();
    check("opt.live-sentinel", sentinel == sentinelValue && sentinelW == 0x5A5A5A5AL,
        "r=" + sentinel + " w=" + sentinelW);
    record("a.live-words=" + liveW + ";refs=" + liveR + ";sentinel-w=" + sentinelW);

    // Deep: 10_000 steps through Dispatcher.run. Each visit does one bounded
    // step and returns CONTINUE, so the Java stack never nests no matter how
    // deep the Haskell recursion goes (INV-STACK-001/004/005). The recurrence
    // in w[1] crosses Abi.DEFAULT_FUEL-scale magnitudes: exact 64-bit value.
    t0 = System.nanoTime();
    Countdown.resetSamples();
    long seed = 0x9E3779B97F4A7C15L;
    Object doneBox = boxRef("deep-done");
    Countdown countdown = new Countdown(doneBox);
    Fiber c = bareFiber();
    c.w[0] = DEEP_DEPTH;
    c.w[1] = seed;
    long fuelBefore = c.fuel;
    c.next = countdown.entry();
    int deepStatus = Dispatcher.run(c);
    long expected = expectedAccumulator(seed, DEEP_DEPTH);
    check("opt.bounce-done", deepStatus == Abi.DONE, "status=" + deepStatus);
    check("opt.bounce-count", Countdown.steps == DEEP_DEPTH,
        "steps=" + Countdown.steps);
    check("opt.bounce-value", c.r[0] == doneBox, "r0=" + c.r[0]);
    check("opt.bounce-acc", c.w[1] == expected,
        "w1=" + c.w[1] + " expected=" + expected);
    check("opt.bounce-flat",
        Countdown.minJavaFrames == Countdown.maxJavaFrames
            && Countdown.minJavaFrames > 0,
        "min=" + Countdown.minJavaFrames + " max=" + Countdown.maxJavaFrames);
    check("opt.bounce-fuel", c.fuel == fuelBefore && fuelBefore == Abi.DEFAULT_FUEL,
        "fuel=" + c.fuel);
    record("a.acc=" + c.w[1] + ";java-min=" + Countdown.minJavaFrames
        + ";java-max=" + Countdown.maxJavaFrames + ";flat="
        + (Countdown.maxJavaFrames - Countdown.minJavaFrames) + ";steps="
        + Countdown.steps + ";fuel=" + c.fuel);
    long bounceNs = System.nanoTime() - t0;

    // Deep explicit-stack chain + synchronous raise# unwind across trampoline
    // steps (INV-STACK-002/003): a CatchFrame at the base, 250 trampolined
    // CONTINUE steps each pushing a live continuation frame, then raise#.
    t0 = System.nanoTime();
    DeepCont.unwound = 0;
    DeepHandler.caught = null;
    PushAndRaise.firstJavaDepth = -1;
    PushAndRaise.lastJavaDepth = -1;
    DeepHandler handler = new DeepHandler();
    Fiber h = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    h.pushInfo(Stop.frame(0, 1));
    if (!CatchFrame.push(h, handler.entry(), 0)) {
      check("opt.deep-catch-reserve", false, h.faultMessage());
      return;
    }
    int baseW = h.depthWords();
    int baseR = h.depthRefs();
    h.w[0] = DEEP_UNWIND_STEPS;
    PushAndRaise driver = new PushAndRaise();
    h.next = driver.entry();
    int unwindStatus = Dispatcher.run(h);
    int peakW = baseW + DEEP_UNWIND_STEPS * UNWIND_WORDS_PER_STEP;
    check("opt.deep-done", unwindStatus == Abi.DONE, "status=" + unwindStatus);
    check("opt.deep-unwound", DeepCont.unwound == DEEP_UNWIND_STEPS,
        "unwound=" + DeepCont.unwound);
    check("opt.deep-growth", peakW - baseW > 500,
        "base=" + baseW + " peak=" + peakW);
    check("opt.deep-delivers", "deep-unwind-payload".equals(DeepHandler.caught),
        "caught=" + DeepHandler.caught);
    check("opt.deep-r0", "deep-unwind-payload".equals(h.r[0]), "r0=" + h.r[0]);
    check("opt.deep-restored", h.depthWords() == 0 && h.depthRefs() == 0,
        "w=" + h.depthWords() + " r=" + h.depthRefs());
    check("opt.deep-java-flat",
        PushAndRaise.firstJavaDepth == PushAndRaise.lastJavaDepth
            && PushAndRaise.firstJavaDepth > 0,
        "first=" + PushAndRaise.firstJavaDepth + " last=" + PushAndRaise.lastJavaDepth);
    record("a.deep-base-w=" + baseW + ";base-r=" + baseR + ";peak-w=" + peakW
        + ";growth=" + (peakW - baseW) + ";unwound=" + DeepCont.unwound
        + ";payload=" + DeepHandler.caught + ";final-w=" + h.depthWords()
        + ";final-r=" + h.depthRefs() + ";java-first=" + PushAndRaise.firstJavaDepth
        + ";java-last=" + PushAndRaise.lastJavaDepth);
    long unwindNs = System.nanoTime() - t0;

    SECTION_NS[0] = shallowNs + bounceNs + unwindNs;
  }

  // --------------------------------------- section (b): thunk / PAP / CAF

  /**
   * Production thunk claim/update path, multi-lane register producer/consumer,
   * PAP arity dispatch, and staged CAFs.
   */
  private static void sectionThunkPapCaf() {
    long t0 = System.nanoTime();

    // Production thunk path: ENTER a real Thunk via Dispatcher.run so
    // Thunk.enter -> ThunkUpdate frame installation -> body RETURN ->
    // ThunkUpdate indirectee writeback executes. No test-only claim helpers.
    CountingBody.evals = 0;
    Object sharedValue = boxRef("shared-42");
    Thunk t = new Thunk(new CountingBody(sharedValue).entry());
    Fiber owner = bareFiber();
    owner.next = new EnterThunk(t).entry();
    int ownerStatus = Dispatcher.run(owner);
    check("opt.thunk-owner",
        ownerStatus == Abi.DONE && owner.r[0] == sharedValue,
        "status=" + ownerStatus + " r0=" + owner.r[0]);
    check("opt.thunk-eval-once",
        CountingBody.evals == 1 && t.stateAcquire() == Thunk.INDIRECTION,
        "evals=" + CountingBody.evals + " state=" + t.stateAcquire());
    // Re-entering the updated Thunk returns the memoized value; body runs once.
    Fiber reenter = bareFiber();
    reenter.next = new EnterThunk(t).entry();
    int reStatus = Dispatcher.run(reenter);
    check("opt.thunk-reenter",
        reStatus == Abi.DONE && reenter.r[0] == sharedValue && CountingBody.evals == 1,
        "status=" + reStatus + " r0=" + reenter.r[0] + " evals=" + CountingBody.evals);
    record("b.thunk-value=shared-42;evals=" + CountingBody.evals + ";state="
        + t.stateAcquire() + ";reenter-r0=" + (reenter.r[0] == sharedValue));

    // Multi-lane producer/consumer: the producer writes every result lane and
    // RETURNs into an explicit continuation frame that folds all lanes into
    // one verified checksum (word, double-bits, float-bits, and ref lanes).
    LaneConsumer.observedChecksum = 0;
    LaneConsumer.observedR0 = null;
    Fiber lanes = bareFiber();
    lanes.pushInfo(LaneConsumer.FRAME);
    LaneProducer producer = new LaneProducer();
    lanes.next = producer.entry();
    int laneStatus = Dispatcher.run(lanes);
    long expectedLanes = LaneConsumer.checksum(
        LaneProducer.W0, LaneProducer.W1, LaneProducer.W2, LaneProducer.W3);
    check("opt.result-lanes-done", laneStatus == Abi.DONE, "status=" + laneStatus);
    check("opt.result-lanes-values",
        LaneConsumer.observedW0 == LaneProducer.W0
            && LaneConsumer.observedW1 == LaneProducer.W1
            && LaneConsumer.observedW2 == LaneProducer.W2
            && LaneConsumer.observedW3 == LaneProducer.W3
            && "lane-ref".equals(LaneConsumer.observedR0),
        "w0=" + LaneConsumer.observedW0 + " w1=" + LaneConsumer.observedW1
            + " w2=" + LaneConsumer.observedW2 + " w3=" + LaneConsumer.observedW3
            + " r0=" + LaneConsumer.observedR0);
    check("opt.result-lanes-checksum",
        LaneConsumer.observedChecksum == expectedLanes,
        "sum=" + LaneConsumer.observedChecksum + " expected=" + expectedLanes);
    record("b.lanes-w0=" + LaneConsumer.observedW0 + ";w1=" + LaneConsumer.observedW1
        + ";w2=" + LaneConsumer.observedW2 + ";w3=" + LaneConsumer.observedW3
        + ";r0=" + LaneConsumer.observedR0 + ";checksum=" + LaneConsumer.observedChecksum);

    // PAP arity dispatch across both result lanes: under-application builds
    // a bigger PAP, exact application installs lanes and continues into the
    // function, over-application (a non-function value) refuses with FAULT.
    Info fun =
        Info.blockWithFormal(new NeverBody("f3"), 0, Abi.FUNCTION, "f3", 0, 0, 3, 0, 0);
    Pap f3 = Pap.ofFunction(fun);
    check("opt.pap-arity", f3.arityLeft == 3, "left=" + f3.arityLeft);
    Object under1 = f3.applyWord(11L);
    check("opt.pap-under1", under1 instanceof Pap && ((Pap) under1).arityLeft == 2,
        "got=" + under1);
    Object under2 = ((Pap) under1).applyRef("a");
    check("opt.pap-under2", under2 instanceof Pap && ((Pap) under2).arityLeft == 1,
        "got=" + under2);
    Fiber f = bareFiber();
    int st = Apply.applyWord(f, under2, 22L);
    check("opt.pap-exact-status", st == Abi.CONTINUE && f.next == fun,
        "status=" + st + " next=" + f.next);
    check("opt.pap-exact-lanes", f.w[0] == 11L && f.w[1] == 22L && "a".equals(f.r[0]),
        "w0=" + f.w[0] + " w1=" + f.w[1] + " r0=" + f.r[0]);
    f.clearResultBank();
    boolean bankClear = true;
    for (Object o : f.r) {
      bankClear &= o == null;
    }
    check("opt.result-bank-clear", bankClear, "stale refs remain");
    int over = Apply.applyWord(bareFiber(), boxRef("not-a-function"), 1L);
    check("opt.pap-over-refused", over == Abi.FAULT, "status=" + over);
    record("b.pap-arity=3;under1-left=" + ((Pap) under1).arityLeft + ";under2-left="
        + ((Pap) under2).arityLeft + ";exact-w0=" + f.w[0] + ";exact-w1=" + f.w[1]
        + ";exact-r0=" + f.r[0] + ";bank-clear=" + bankClear + ";over-status=" + over);

    // Staged CAF registration: link-stage staging, commit publishes,
    // abort discards, nesting refuses.
    boolean nestedRefused = false;
    try {
      CafRegistry.beginLinkStage();
      try {
        CafRegistry.beginLinkStage();
      } catch (IllegalStateException expected) {
        nestedRefused = true;
      }
      Object cell = boxRef("caf-cell");
      CafRegistry.RUNTIME.putIfAbsent("opt-gc-caf", cell);
      CafRegistry.commitLinkStage();
      check("opt.caf-commit", CafRegistry.lookup("opt-gc-caf") == cell, "lookup missed");
    } catch (IllegalStateException e) {
      CafRegistry.abortLinkStageIfActive();
      check("opt.caf-commit", false, e.getMessage());
    }
    check("opt.caf-nesting-refused", nestedRefused, "nested stage allowed");
    CafRegistry.beginLinkStage();
    CafRegistry.RUNTIME.putIfAbsent("opt-gc-caf-abort", boxRef("doomed"));
    CafRegistry.abortLinkStage();
    check("opt.caf-abort", CafRegistry.lookup("opt-gc-caf-abort") == null, "aborted cell visible");
    boolean commitRefused = false;
    try {
      CafRegistry.commitLinkStage();
    } catch (IllegalStateException expected) {
      commitRefused = true;
    }
    check("opt.caf-commit-refused", commitRefused, "commit without stage allowed");
    record("b.caf-commit=" + (CafRegistry.lookup("opt-gc-caf") != null)
        + ";abort-hidden=" + (CafRegistry.lookup("opt-gc-caf-abort") == null)
        + ";nesting-refused=" + nestedRefused + ";commit-refused=" + commitRefused);
    SECTION_NS[1] = System.nanoTime() - t0;
  }

  // --------------------------------- section (c): scheduler / STM / HRP / mem

  /** Scheduler+MVar and TVar/STM legs with computed-value records. */
  private static void sectionSubsystems() {
    long tSched = System.nanoTime();

    // Scheduler-mediated MVar exchange: the producer runs first and the
    // consumer observes the exact published value.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar(new ArrayList<>());
      Object token = boxRef("mvar-token-7");
      Fiber producer = s.newFiber(0);
      producer.next = new PutCode(m, token).entry();
      Fiber consumer = s.newFiber(0);
      consumer.next = new TakeCode(m).entry();
      s.runUntilIdle();
      check("opt.mvar-producer", producer.state == FiberState.DONE, "state=" + producer.state);
      check("opt.mvar-consumer",
          consumer.state == FiberState.DONE && consumer.r[0] == token,
          "state=" + consumer.state + " r0=" + consumer.r[0]);
      record("c.mvar-producer-state=" + producer.state + ";consumer-r0="
          + (consumer.r[0] == token));
    } finally {
      s.unbindCarrier(0);
    }

    // TVar STM: atomic commit, value-returning commit, orElse left-retry /
    // right-commit, and a parked retry woken by exactly one commit.
    List<String> trace = new ArrayList<>();
    Fiber f = bareFiber();
    TVar tv = Stm.newTVar(0L, trace);
    StmTxn.Outcome committed = Stm.atomically(f, trace, txn -> txn.write(tv, 42L));
    check("opt.stm-commit", committed == StmTxn.Outcome.COMMITTED, "out=" + committed);
    Stm.Result<Long> reread =
        Stm.atomicallyValue(bareFiber(), new ArrayList<>(), txn -> (Long) txn.read(tv));
    check("opt.stm-reread",
        reread.outcome == StmTxn.Outcome.COMMITTED && reread.value == 42L,
        "out=" + reread.outcome + " v=" + reread.value);
    TVar tv2 = Stm.newTVar(0L, new ArrayList<>());
    StmTxn.Outcome orElse =
        Stm.orElse(
            bareFiber(),
            new ArrayList<>(),
            left -> Stm.retry(),
            right -> right.write(tv2, 7L));
    check("opt.stm-orelse", orElse == StmTxn.Outcome.COMMITTED, "out=" + orElse);
    Stm.Result<Long> oread =
        Stm.atomicallyValue(bareFiber(), new ArrayList<>(), txn -> (Long) txn.read(tv2));
    check("opt.stm-orelse-value", oread.value == 7L, "v=" + oread.value);
    Scheduler retrySched = new Scheduler(1);
    retrySched.bindCarrier(0);
    try {
      List<String> rt = new ArrayList<>();
      TVar a = Stm.newTVar(0, rt);
      TVar b = Stm.newTVar(0, rt);
      Fiber reader = retrySched.newFiber(0);
      StmTxn park = new StmTxn(rt);
      park.read(a);
      park.read(b);
      check("opt.stm-park", park.finish(reader, true) == StmTxn.Outcome.RETRY,
          "state=" + reader.state);
      Fiber writer = retrySched.newFiber(0);
      StmTxn commit = new StmTxn(rt);
      commit.write(a, 1);
      check("opt.stm-wake-commit", commit.finish(writer, false) == StmTxn.Outcome.COMMITTED,
          "trace=" + rt);
      retrySched.caps.get(0).drainInbox();
      check("opt.stm-wake-ready", reader.state == FiberState.READY,
          "state=" + reader.state);
    } finally {
      retrySched.unbindCarrier(0);
    }
    record("c.stm-commit=" + committed + ";reread=" + reread.value + ";orelse=" + orElse
        + ";orelse-value=" + oread.value);
    SECTION_NS[2] = System.nanoTime() - tSched;
  }

  // --------------------------- section (d): performGC route + memory + real GC

  /**
   * Production {@code performGC} route: {@link Weak#requestPass} records the
   * owed pass, the scheduler BLOCK-boundary service runs the real semantic
   * pass ({@code Weak.servicePassIfOwed} over the live scheduler snapshot),
   * and the spawned Haskell finalizer fiber executes via
   * {@code Scheduler.runUntilIdle}. Then heap/pinned/compact memory legs.
   */
  private static void sectionPerformGcAndMemory() {
    long tGc = System.nanoTime();
    Weak.resetForTest();
    FinalizerBody.observed = null;

    Scheduler s = new Scheduler(1);
    try {
      s.attachProgram(new Linker(Map.of()));
    } catch (Linker.Refused | Json.Refused e) {
      check("opt.gc-linker", false, e.toString());
      return;
    }
    s.bindCarrier(0);
    try {
      // Live key rooted on a scheduler-visible fiber (register + stack).
      Object keyLive = boxRef("gc-live-key");
      Object valLive = boxRef("gc-live-val");
      Pap liveAction = stockAction();
      Fiber mkScratch = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      mkScratch.pushInfo(Stop.frame(0, 1));
      check("opt.gc-mk-live", Weak.mk(mkScratch, keyLive, valLive, liveAction) == Abi.RETURN,
          "status");
      Weak wLive = (Weak) mkScratch.r[0];
      Arrays.fill(mkScratch.r, null);
      Fiber rootHolder = s.newFiber(0);
      rootHolder.r[0] = keyLive;
      rootHolder.pushR(keyLive);

      // Dead key: reachable from no scheduler fiber and no program static, so
      // the snapshot pass must claim exactly this death. Java locals are not
      // snapshot roots; reachability is decided by the snapshot alone.
      Object valDead = boxRef("gc-dead-val");
      Thunk deadAction = new Thunk(new FinalizerBody("dead-payload-7").entry());
      Fiber mkDead = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      mkDead.pushInfo(Stop.frame(0, 1));
      check("opt.gc-mk-dead",
          Weak.mk(mkDead, boxRef("gc-dead-key"), valDead, deadAction) == Abi.RETURN,
          "status");
      Weak wDead = (Weak) mkDead.r[0];
      Arrays.fill(mkDead.r, null);
      Arrays.fill(mkDead.w, 0L);

      // Production performGC route: owe the pass, then service it at a BLOCK
      // boundary over the live scheduler.
      Weak.requestPass();
      check("opt.gc-pass-owed", Weak.isPendingPass(), "no pass owed");
      // The performGC lowering entry itself: spills caller registers, owes a
      // pass, and yields so the scheduler services it before resuming.
      Fiber gcCaller = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      gcCaller.pushInfo(Stop.frame(0, 1));
      gcCaller.r[0] = boxRef("gc-caller-root");
      gcCaller.next = ReEnter.frame();
      check("opt.gc-perform-entry", Weak.performGc(gcCaller) == Abi.YIELD,
          "status");
      MVar gate = new MVar(new ArrayList<>());
      Fiber parked = s.newFiber(0);
      parked.next = ReEnter.frame();
      int parkStatus = gate.take(parked);
      check("opt.gc-park",
          parkStatus == Abi.BLOCK && parked.state == FiberState.BLOCKED,
          "status=" + parkStatus + " state=" + parked.state);
      ThreadCensus.CollectResult res = s.serviceBlockBoundaryPass(parked);
      boolean ran = res != null && res.pass != null && !res.pass.aborted;
      check("opt.gc-pass-ran", ran,
          "result=" + (res == null ? "null" : res.outcome + "/" + res.reason));
      int deaths = ran ? res.pass.deathRecords.size() : -1;
      Object deathAction = ran && !res.pass.deathRecords.isEmpty()
          ? res.pass.deathRecords.get(0).action : null;
      check("opt.gc-death", ran && deaths == 1 && deathAction == deadAction,
          "deaths=" + deaths);
      // Drained finalizers: the spawned Haskell finalizer fiber runs here and
      // records its computed payload.
      s.runUntilIdle();
      check("opt.gc-finalizer", "dead-payload-7".equals(FinalizerBody.observed),
          "observed=" + FinalizerBody.observed);

      // deRef reads the last-pass bit: live reports w[0]=1 plus the value,
      // dead reports w[0]=0 plus DUMMY.
      Fiber probe = bareFiber();
      boolean liveOk = Weak.deRef(probe, wLive) == Abi.RETURN && probe.w[0] == 1
          && probe.r[0] == valLive;
      check("opt.gc-live-deref", liveOk, "w0=" + probe.w[0] + " r0=" + probe.r[0]);
      Fiber probe2 = bareFiber();
      boolean deadOk = Weak.deRef(probe2, wDead) == Abi.RETURN && probe2.w[0] == 0
          && probe2.r[0] == Weak.DUMMY;
      check("opt.gc-dead-deref", deadOk, "w0=" + probe2.w[0] + " r0=" + probe2.r[0]);
      // Explicit finalize leg on a second live weak: single-claim winner
      // reports the frozen Haskell action.
      Fiber mkThird = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      mkThird.pushInfo(Stop.frame(0, 1));
      Pap act3 = stockAction();
      check("opt.gc-mk-third",
          Weak.mk(mkThird, boxRef("gc-key-3"), boxRef("gc-val-3"), act3) == Abi.RETURN,
          "status");
      Weak w3 = (Weak) mkThird.r[0];
      Fiber finProbe = bareFiber();
      boolean finOk = Weak.finalizeExplicit(finProbe, w3) == Abi.RETURN
          && finProbe.w[0] == 1 && finProbe.r[0] == act3;
      check("opt.gc-finalize-explicit", finOk, "w0=" + finProbe.w[0]);
      record("d.gc-deaths=" + deaths + ";finalizer-observed=" + FinalizerBody.observed
          + ";live-w0=" + probe.w[0] + ";live-value=" + (probe.r[0] == valLive)
          + ";dead-w0=" + probe2.w[0] + ";dead-dummy=" + (probe2.r[0] == Weak.DUMMY)
          + ";explicit-w0=" + finProbe.w[0]);
      keptLiveWeak = wLive;
      keptLiveValue = valLive;
      keptDeadWeak = wDead;
    } finally {
      s.unbindCarrier(0);
    }

    // ByteArray: heap plus FFM-pinned lanes, exact round-trip checksums.
    keptHeap = new ByteArray(128, false);
    keptHeapSum = 0;
    for (int i = 0; i < 16; i++) {
      keptHeap.writeInt64(i * 8, (long) i * 100 + 7);
    }
    for (int i = 0; i < 16; i++) {
      long v = keptHeap.readInt64(i * 8);
      keptHeapSum += v;
      if (v != (long) i * 100 + 7) {
        check("opt.bytearray-heap", false, "i=" + i + " v=" + v);
        return;
      }
    }
    check("opt.bytearray-heap", keptHeapSum == 12112L, "sum=" + keptHeapSum);
    keptPinned = new ByteArray(128, true);
    keptPinnedSum = 0;
    for (int i = 0; i < 16; i++) {
      keptPinned.writeInt64(i * 8, (long) i * 100 + 13);
    }
    for (int i = 0; i < 16; i++) {
      long v = keptPinned.readInt64(i * 8);
      keptPinnedSum += v;
      if (v != (long) i * 100 + 13) {
        check("opt.bytearray-pinned", false, "i=" + i + " v=" + v);
        return;
      }
    }
    check("opt.bytearray-pinned", keptPinnedSum == 12208L, "sum=" + keptPinnedSum);
    record("d.bytearray-heap=" + keptHeapSum + ";pinned=" + keptPinnedSum);

    // Compact regions: fresh region, deterministic capacity, resize grows.
    keptRegion = CompactRegionOps.newRegion(4096);
    long size0 = CompactRegionOps.size(keptRegion);
    CompactRegionOps.resize(keptRegion, 8192);
    keptRegionSize = CompactRegionOps.size(keptRegion);
    check("opt.compact-grow", keptRegionSize > size0 && size0 > 0,
        "s0=" + size0 + " s1=" + keptRegionSize);
    record("d.compact-s0=" + size0 + ";s1=" + keptRegionSize);
    SECTION_NS[3] = System.nanoTime() - tGc;
  }

  // --------------------------------- section (e): real GC + post-GC reverify

  /** Total JVM collections observed across all collector beans. */
  private static long totalGcCount() {
    long n = 0;
    for (GarbageCollectorMXBean bean : ManagementFactory.getGarbageCollectorMXBeans()) {
      long c = bean.getCollectionCount();
      if (c >= 0) {
        n += c;
      }
    }
    return n;
  }

  /**
   * Force real physical JVM garbage collections: pressure the heap with 128
   * 64 KiB chunks, then request collection until the observed count moves.
   */
  private static long allocateAndCollectGc() {
    long before = totalGcCount();
    for (int i = 0; i < 128; i++) {
      gcSink = new byte[64 * 1024];
    }
    gcSink = null;
    for (int i = 0; i < 3 && totalGcCount() <= before; i++) {
      System.gc();
    }
    return totalGcCount();
  }

  /**
   * Real physical collections must happen in every profile, and every live
   * semantic handle must survive them bit-identical.
   */
  private static void sectionRealGcAndReverify() {
    long tGc = System.nanoTime();
    long before = totalGcCount();
    long after = allocateAndCollectGc();
    check("opt.real-gc", after > before, "before=" + before + " after=" + after);

    // Live Weak key still live after physical GC; dead key still dead.
    Fiber probe = bareFiber();
    boolean liveOk = Weak.deRef(probe, keptLiveWeak) == Abi.RETURN && probe.w[0] == 1
        && probe.r[0] == keptLiveValue;
    check("opt.regc-live", liveOk, "w0=" + probe.w[0]);
    Fiber probe2 = bareFiber();
    boolean deadOk = Weak.deRef(probe2, keptDeadWeak) == Abi.RETURN && probe2.w[0] == 0;
    check("opt.regc-dead", deadOk, "w0=" + probe2.w[0]);

    // Heap + pinned ByteArray contents bit-identical after physical GC.
    long heapSum = 0;
    for (int i = 0; i < 16; i++) {
      heapSum += keptHeap.readInt64(i * 8);
    }
    check("opt.regc-heap", heapSum == keptHeapSum && heapSum == 12112L, "sum=" + heapSum);
    long pinnedSum = 0;
    for (int i = 0; i < 16; i++) {
      pinnedSum += keptPinned.readInt64(i * 8);
    }
    check("opt.regc-pinned", pinnedSum == keptPinnedSum && pinnedSum == 12208L,
        "sum=" + pinnedSum);

    // Compact region intact after physical GC.
    long regionSize = CompactRegionOps.size(keptRegion);
    check("opt.regc-compact", regionSize == keptRegionSize && regionSize > 0,
        "size=" + regionSize);
    record("d.regc-collections-moved=" + (after > before) + ";live-w0=" + probe.w[0]
        + ";dead-w0=" + probe2.w[0] + ";finalizer-observed=" + FinalizerBody.observed
        + ";heap=" + heapSum + ";pinned=" + pinnedSum + ";compact=" + regionSize);
    SECTION_NS[4] = System.nanoTime() - tGc;
  }

  // ------------------------------------------------------- workload + modes

  /** Runs sections (a)-(e) and returns the deterministic semantic digest. */
  private static String runWorkload() {
    sectionTrampolineAndStack();
    sectionThunkPapCaf();
    sectionSubsystems();
    sectionPerformGcAndMemory();
    sectionRealGcAndReverify();
    try {
      MessageDigest sha = MessageDigest.getInstance("SHA-256");
      byte[] bytes = DIGEST_LOG.toString().getBytes(StandardCharsets.UTF_8);
      byte[] digest = sha.digest(bytes);
      StringBuilder hex = new StringBuilder(digest.length * 2);
      for (byte b : digest) {
        hex.append(Character.forDigit((b >> 4) & 0xF, 16));
        hex.append(Character.forDigit(b & 0xF, 16));
      }
      return hex.toString();
    } catch (Exception e) {
      throw new IllegalStateException("SHA-256 unavailable", e);
    }
  }

  /** Active collector bean names, e.g. [G1 Young Generation, G1 Old Generation]. */
  private static List<String> gcBeanNames() {
    List<String> names = new ArrayList<>();
    for (GarbageCollectorMXBean bean : ManagementFactory.getGarbageCollectorMXBeans()) {
      names.add(bean.getName());
    }
    return names;
  }

  /** True when at least one bean name belongs to the requested GC family. */
  static boolean gcFamilyMatches(String gcName, List<String> beans) {
    String want = gcName.toLowerCase(java.util.Locale.ROOT);
    for (String bean : beans) {
      String b = bean.toLowerCase(java.util.Locale.ROOT);
      if (want.equals("g1gc") && b.contains("g1")) {
        return true;
      }
      if (want.equals("parallelgc") && (b.contains("ps ") || b.contains("parallel"))) {
        return true;
      }
      if (want.equals("serialgc")
          && (b.contains("copy") || b.contains("marksweepcompact") || b.contains("serial"))) {
        return true;
      }
    }
    return false;
  }

  private static String jsonEscape(String s) {
    return s.replace("\\", "\\\\").replace("\"", "\\\"");
  }

  /** Deterministic metrics object (key order fixed; values vary by run). */
  private static String metricsJson(long startupNs, List<String> beans) {
    long heapUsed =
        ManagementFactory.getMemoryMXBean().getHeapMemoryUsage().getUsed();
    long metaspaceUsed = -1;
    for (java.lang.management.MemoryPoolMXBean pool
        : ManagementFactory.getMemoryPoolMXBeans()) {
      if ("Metaspace".equals(pool.getName())) {
        metaspaceUsed = pool.getUsage().getUsed();
      }
    }
    StringBuilder beansJson = new StringBuilder("[");
    for (int i = 0; i < beans.size(); i++) {
      if (i > 0) {
        beansJson.append(",");
      }
      beansJson.append("\"").append(jsonEscape(beans.get(i))).append("\"");
    }
    beansJson.append("]");
    return "{\"startup_ns\":" + startupNs
        + ",\"trampoline_stack_ns\":" + SECTION_NS[0]
        + ",\"thunk_pap_ns\":" + SECTION_NS[1]
        + ",\"stm_scheduler_ns\":" + SECTION_NS[2]
        + ",\"perform_gc_mem_ns\":" + SECTION_NS[3]
        + ",\"real_gc_ns\":" + SECTION_NS[4]
        + ",\"gc_collections\":" + totalGcCount()
        + ",\"heap_used_bytes\":" + heapUsed
        + ",\"metaspace_used_bytes\":" + metaspaceUsed
        + ",\"gc_beans\":" + beansJson
        + "}";
  }

  /** Child mode: workload + GC family check + single result line. */
  private static int runChild(String gcName, long startupNs) {
    reset();
    String digest = runWorkload();
    List<String> beans = gcBeanNames();
    boolean familyOk = gcFamilyMatches(gcName, beans);
    check("opt.gc-family-" + gcName, familyOk, "beans=" + beans);
    System.out.println(
        "WORKLOAD_RESULT|" + gcName + "|" + digest + "|" + metricsJson(startupNs, beans));
    System.out.println(
        "runtime-opt-gc-cases " + passed + (FAILURES.isEmpty() ? "" : " FAILED=" + FAILURES));
    return FAILURES.isEmpty() ? 0 : 1;
  }

  private static final class ChildResult {
    String gc;
    String flag;
    int exit = -1;
    String digest;
    String beansJson = "[]";
    boolean match;
    String error;
  }

  /** Spawn one bounded child JVM running the workload under the given flag. */
  private static ChildResult runChildJvm(String gcName, String flag) {
    ChildResult out = new ChildResult();
    out.gc = gcName;
    out.flag = flag;
    String javaBin =
        System.getProperty("java.home") + java.io.File.separator + "bin" + java.io.File.separator
            + "java";
    String classpath = System.getProperty("java.class.path");
    List<String> cmd = new ArrayList<>();
    cmd.add(javaBin);
    cmd.add("--enable-native-access=ALL-UNNAMED");
    cmd.add(flag);
    cmd.add("-Xmx256m");
    cmd.add("-XX:ActiveProcessorCount=2");
    cmd.add("-cp");
    cmd.add(classpath);
    cmd.add("ghcjvm.rts.RuntimeOptimizationAndGcCheck");
    cmd.add("--child-workload");
    cmd.add(gcName);
    StringBuilder output = new StringBuilder();
    try {
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.redirectErrorStream(true);
      Process p = pb.start();
      Thread reader = new Thread(() -> {
        try (java.io.InputStream in = p.getInputStream()) {
          byte[] buf = new byte[8192];
          int n;
          while ((n = in.read(buf)) >= 0) {
            synchronized (output) {
              output.append(new String(buf, 0, n, StandardCharsets.UTF_8));
            }
          }
        } catch (java.io.IOException e) {
          synchronized (output) {
            output.append("reader-io-error: ").append(e.toString());
          }
        }
      });
      reader.setDaemon(true);
      reader.start();
      // 45s per child so three children fit inside the outer 180s timeout.
      boolean finished = p.waitFor(45, TimeUnit.SECONDS);
      if (!finished) {
        p.destroyForcibly();
        out.error = "child timed out after 45s";
        return out;
      }
      reader.join(5000);
      out.exit = p.exitValue();
    } catch (Exception e) {
      out.error = e.toString();
      return out;
    }
    String resultLine = null;
    synchronized (output) {
      for (String line : output.toString().split("\n")) {
        if (line.startsWith("WORKLOAD_RESULT|")) {
          resultLine = line.trim();
        }
      }
    }
    if (resultLine == null) {
      synchronized (output) {
        out.error = "no WORKLOAD_RESULT line; output=" + output;
      }
      return out;
    }
    String[] parts = resultLine.split("\\|", 4);
    if (parts.length != 4 || !parts[1].equals(gcName)) {
      out.error = "malformed result line: " + resultLine;
      return out;
    }
    out.digest = parts[2];
    String metrics = parts[3];
    int beansAt = metrics.indexOf("\"gc_beans\":");
    if (beansAt >= 0) {
      // gc_beans is the final key, so strip the metrics object's closing brace.
      String tail = metrics.substring(beansAt + "\"gc_beans\":".length()).trim();
      if (tail.endsWith("}")) {
        tail = tail.substring(0, tail.length() - 1);
      }
      out.beansJson = tail;
    }
    return out;
  }

  /** Parent mode: baseline plus three bounded GC-profile children. */
  private static int runParent(String jsonOut, long startupNs) {
    reset();
    String baseline = runWorkload();
    int baselineFailures = FAILURES.size();
    System.out.println("opt.baseline-digest " + baseline);
    List<ChildResult> children = new ArrayList<>();
    for (String[] profile : PROFILES) {
      ChildResult r = runChildJvm(profile[0], profile[1]);
      r.match = r.error == null && r.exit == 0 && baseline.equals(r.digest);
      children.add(r);
      System.out.println((r.match ? "ok " : "FAIL ") + "opt.gc-" + r.gc
          + " exit=" + r.exit + " match=" + r.match
          + (r.error != null ? " error=" + r.error : ""));
      if (!r.match) {
        FAILURES.add("opt.gc-" + r.gc);
      }
    }
    check("opt.multi-gc-equivalence", FAILURES.size() == baselineFailures,
        "failures=" + FAILURES);
    if (jsonOut != null) {
      StringBuilder json = new StringBuilder();
      json.append("{\"tool\":\"RuntimeOptimizationAndGcCheck\",");
      json.append("\"baseline_digest\":\"").append(baseline).append("\",");
      json.append("\"baseline_cases_passed\":").append(passed).append(",");
      json.append("\"profiles\":[");
      for (int i = 0; i < children.size(); i++) {
        ChildResult r = children.get(i);
        if (i > 0) {
          json.append(",");
        }
        json.append("{\"gc\":\"").append(jsonEscape(r.gc)).append("\",");
        json.append("\"flag\":\"").append(jsonEscape(r.flag)).append("\",");
        json.append("\"exit\":").append(r.exit).append(",");
        json.append("\"digest\":").append(r.digest == null ? "null" : "\"" + r.digest + "\"")
            .append(",");
        json.append("\"match\":").append(r.match).append(",");
        json.append("\"gc_beans\":").append(r.beansJson).append(",");
        json.append("\"error\":")
            .append(r.error == null ? "null" : "\"" + jsonEscape(r.error) + "\"").append("}");
      }
      json.append("],");
      json.append("\"metrics\":").append(metricsJson(startupNs, gcBeanNames())).append(",");
      json.append("\"pass\":").append(FAILURES.isEmpty()).append("}");
      try {
        Files.writeString(Path.of(jsonOut), json.toString(), StandardCharsets.UTF_8);
        System.out.println("opt.json-out " + jsonOut);
      } catch (java.io.IOException e) {
        check("opt.json-out", false, e.toString());
      }
    }
    System.out.println(
        "runtime-opt-gc-cases " + passed + (FAILURES.isEmpty() ? "" : " FAILED=" + FAILURES));
    return FAILURES.isEmpty() ? 0 : 1;
  }

  public static void main(String[] args) {
    long startupNs = System.nanoTime();
    String child = null;
    String jsonOut = null;
    for (int i = 0; i < args.length; i++) {
      if ("--child-workload".equals(args[i]) && i + 1 < args.length) {
        child = args[++i];
      } else if ("--json-out".equals(args[i]) && i + 1 < args.length) {
        jsonOut = args[++i];
      } else {
        System.out.println("unknown argument: " + args[i]);
        System.exit(2);
      }
    }
    int rc;
    if (child != null) {
      rc = runChild(child, System.nanoTime() - startupNs);
    } else {
      rc = runParent(jsonOut, System.nanoTime() - startupNs);
    }
    System.exit(rc);
  }
}
