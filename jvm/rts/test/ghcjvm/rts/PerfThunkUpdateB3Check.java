// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * B3 thunk entry / black-hole claim / update-frame / indirection-collapse
 * check (P0 {@code perf-parity-100pct}, lazy {@code NoFib} &amp;
 * {@code benchmarks/suite} re-entry and update paths).
 *
 * <p>Slice under test (only {@code Thunk.java} plus {@code ThunkUpdate.java}
 * change, plus this check):
 *
 * <ul>
 *   <li>Note [B3 Thunk Entry Indirection Collapse]: the {@code ApStack}
 *   suspension re-claim arm moves verbatim out of {@link
 *   #enterIndirectee} into the cold {@code enterSuspendedApStack} helper,
 *   so the hot evaluated-thunk re-entry hit collapses to the marker
 *   checks plus one unbox (282 B {@code ->} ~130 B) and C2/Graal can
 *   inline it into {@link #enter} again.
 *   <li>{@code publishGeneral} pays one {@code isSingleCarrierFast} poll
 *   per general publish (walk lane and slot lane share the decision)
 *   instead of two.
 *   <li>{@link ThunkUpdate#unwind} rides the single checked two-slot pop
 *   ({@code popThunkUpdatee}) shared with the normal-return path instead
 *   of two {@code popR}s plus a manual decay call.
 * </ul>
 *
 * <p>Pure code motion plus one shared poll: same claim/revert/wakeup
 * ordering, same single-word CAS discipline, same {@code VarHandle} JMM
 * pairing (INV-RTS-002/004), same {@link ThunkRevertJournal}
 * async-exception revert, same {@code noDuplicate#} suspension resume,
 * same update-frame stack representation with zero Java-stack reliance
 * for correctness (INV-STACK-001..005). No new flags, no benchmark,
 * symbol, or posture special-casing (INV-QUAL-006).
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: every hot entry/update/peek method stays under C2
 *   {@code FreqInlineSize} (325 B); the indirection collapse exists only
 *   with the slice (reflective leg fails pre-slice); zero allocation on
 *   the fast update and indirection hits; the steady twin prints
 *   wall/alloc lines feeding the paired A/B leg.
 *   <li>positive (+): single-capability evaluate/publish/re-enter value
 *   conservation, multi-capability racing-claim single evaluation,
 *   async owner-death revert mid-evaluation with waiter retry, journal
 *   checkpoint/revert, recursive-blackhole {@code <<loop>>}, and the
 *   retained thunk/indirection neighbor checks on both flag modes.
 *   <li>negative (-): null thunk/payload size refusal, evaluated /
 *   black-holed / CAF size refusal, post-entry env freeze, double
 *   test-claim, last-writer-wins double update, self-publish cycle
 *   termination, own-blackhole never parks, raise publishing shared
 *   without re-running the body.
 * </ul>
 *
 * <p>Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero. Tally: {@code
 * perf-thunk-update-b3-cases ok}. {@code steady-only} runs just the long
 * steady phase (for the PrintInlining proof leg, which needs a hot
 * compilation of the steady trajectory).
 */
public final class PerfThunkUpdateB3Check {
  private PerfThunkUpdateB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  /**
   * Cached allocation bean and calling-thread id. The bean is resolved
   * once: a fresh {@code getThreadMXBean()} lookup per sample allocates
   * on the calling thread (~792 B) and would swamp the protocol
   * measurement, while the cached {@code getThreadAllocatedBytes} read is
   * allocation-free.
   */
  private static final com.sun.management.ThreadMXBean MX =
      (com.sun.management.ThreadMXBean)
          java.lang.management.ManagementFactory.getThreadMXBean();

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  // ------------------------------------------------------------ scaffolding

  private static final Code DUMMY_CODE = new Code() {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return THUNK_INFO;
    }
  };

  private static final Info THUNK_INFO = Info.thunk(DUMMY_CODE, 0, "b3-thunk");
  private static final Info CON_INFO = Info.constructor("B3Con", 1, new byte[] {Abi.REP_WORD});

  private static Con wordCon(long w) {
    return new Con.W1(CON_INFO, w);
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  private static Fiber bareFiberSmall() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static void inPlainLane(Checked r) {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
    try {
      r.run();
    } catch (Exception e) {
      throw new AssertionError(e);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void inAcquireLane(Checked r) {
    RtsSwitchPoints.resetForTests();
    try {
      r.run();
    } catch (Exception e) {
      throw new AssertionError(e);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private interface Checked {
    void run() throws Exception;
  }

  /** Thunk body returning a fixed value (counts evaluations). */
  private static class ConstBody extends Code {
    private final Object value;
    private final Info self;
    final AtomicInteger count = new AtomicInteger();

    ConstBody(String name, Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body that suspends mid-evaluation, leaving a real black hole. */
  private static final class SuspendBody extends Code {
    private final Info self;

    SuspendBody() {
      this.self = Info.thunk(this, 0, "b3-suspend");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.BLOCK;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Thunk body that enters its own thunk (a compiled self-loop). */
  private static final class SelfEnter extends Code {
    private final Thunk[] box;
    private final Info self;
    int count;

    SelfEnter(Thunk[] box) {
      this.box = box;
      this.self = Info.thunk(this, 0, "b3-self-enter");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count++;
      f.r[0] = box[0];
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "b3-enter-thunk", 0, 0, 0, 0);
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

  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "b3-rec-handler", 0, 0, 0, 0);
    Object got;

    Info entry() {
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

  // ------------------------------------------------------------------ driver

  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      budgetLegs();
    } catch (Throwable t) {
      check("budget-ran", false, t.toString());
    }
    try {
      inPlainLane(PerfThunkUpdateB3Check::zeroAllocLegs);
      inAcquireLane(PerfThunkUpdateB3Check::zeroAllocLegs);
    } catch (Throwable t) {
      check("zero-alloc-ran", false, t.toString());
    }
    try {
      checkSteady(false);
    } catch (Throwable t) {
      check("steady-ran", false, t.toString());
    }
    try {
      inPlainLane(PerfThunkUpdateB3Check::positiveLegs);
      inAcquireLane(PerfThunkUpdateB3Check::positiveLegs);
    } catch (Throwable t) {
      check("positive-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("negative-ran", false, t.toString());
    }
    try {
      neighborLegs();
    } catch (Throwable t) {
      check("neighbors-ran", false, t.toString());
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    System.out.println(passed + " perf-thunk-update-b3-cases ok");
    return FAILURES.size();
  }

  public static void main(String[] args) {
    boolean onlyLong = args.length > 0 && "steady-only".equals(args[0]);
    if (onlyLong) {
      checkSteady(true);
      if (!FAILURES.isEmpty()) {
        System.out.println("failed: " + FAILURES);
        System.exit(1);
      }
      System.out.println("perf-thunk-update-b3-steady ok");
      return;
    }
    int n = run();
    System.out.println(n == 0
        ? "PASS PerfThunkUpdateB3Check"
        : "FAIL PerfThunkUpdateB3Check (" + n + " legs)");
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ regression:
  // C2/Graal inline budgets

  private static int codeLength(Class<?> cls, String method) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(resource + " bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method)) {
          continue;
        }
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
          throw new IllegalStateException(method + " has no Code attribute");
        }
        return code.codeLength();
      }
    }
    throw new IllegalStateException(method + " not found in " + resource);
  }

  private static void budget(String name, Class<?> cls, String method, int limit) {
    try {
      int len = codeLength(cls, method);
      System.out.println("ok b3-size-" + name + " " + len + " B");
      check("budget-" + name + "-under-" + limit, len <= limit, "len=" + len);
    } catch (Throwable t) {
      check("budget-" + name, false, t.toString());
    }
  }

  private static void budgetLegs() {
    // Hot entry / claim / publish / peek / update / measure methods must
    // all stay under C2 FreqInlineSize (325 B). The collapse leg below
    // pins the B3 shape itself (it fails on the pre-slice tree).
    budget("enter", Thunk.class, "enter", 325);
    budget("claim", Thunk.class, "claimUnevaluated", 325);
    budget("begin-eval", Thunk.class, "beginEvaluation", 325);
    budget("publish", Thunk.class, "publish", 325);
    budget("publish-general", Thunk.class, "publishGeneral", 325);
    budget("enter-indirectee", Thunk.class, "enterIndirectee", 325);
    budget("payload-if-indirect", Thunk.class, "payloadIfIndirect", 325);
    budget("unbox-if-indirect", Thunk.class, "unboxIfIndirect", 325);
    budget("payload", Thunk.class, "payload", 325);
    budget("unwrap-whnf-or-null", Thunk.class, "unwrapWhnfOrNull", 325);
    budget("update-run", ThunkUpdate.class, "run", 325);
    budget("update-unwind", ThunkUpdate.class, "unwind", 325);
    budget("closure-size", ThunkClosureSizeOps.class, "thunkSizeWords", 325);

    // The B3 collapse itself: the suspension arm lives out of line, so the
    // hot indirection hit is well inside half the budget. Pre-slice this
    // leg fails twice over (no helper, 282 B hot method).
    boolean helperPresent;
    try {
      Thunk.class.getDeclaredMethod(
          "enterSuspendedApStack", Fiber.class, Object.class, ApStack.class);
      helperPresent = true;
    } catch (NoSuchMethodException e) {
      helperPresent = false;
    }
    check("collapse-helper-present", helperPresent, "no enterSuspendedApStack");
    try {
      int len = codeLength(Thunk.class, "enterIndirectee");
      check("collapse-hot-under-200", len <= 200, "len=" + len);
    } catch (Throwable t) {
      check("collapse-hot-under-200", false, t.toString());
    }
  }

  // ------------------------------------------------- regression: zero alloc

  private static void zeroAllocLegs() {
    String lane = RtsSwitchPoints.isSingleCarrierFast() ? "plain" : "acquire";
    long tid = Thread.currentThread().threadId();
    Con shared = wordCon(0xB3L);

    // Full exact-shape pre-pass on throwaway cells: settles C2 (OSR and
    // recompile) so the measured windows observe steady-state protocol
    // allocation only. Thunk shells are always pre-created, so any
    // measured allocation would be protocol overhead.
    Fiber pre = bareFiber();
    Thunk[] preCells = new Thunk[30_000];
    for (int i = 0; i < preCells.length; i++) {
      preCells[i] = new Thunk(THUNK_INFO);
      preCells[i].tryClaimUnevaluated(pre);
      preCells[i].publish(shared);
    }
    for (int i = 0; i < preCells.length; i++) {
      pre.r[0] = preCells[i];
      preCells[i].enter(pre);
    }

    // Three measured windows per hit shape (min wins): a systematic
    // per-op protocol leak would poison every window equally, while a
    // rare one-time JVM event (class init, compile, sampling) can land in
    // at most one. Thunk shells are pre-created outside every window, so
    // any systematic allocation would be protocol overhead.
    int per = 15_000;
    Fiber f = bareFiber();
    long[] updateDeltas = new long[3];
    boolean updateOk = true;
    for (int w = 0; w < 3; w++) {
      Thunk[] cells = new Thunk[per];
      for (int i = 0; i < per; i++) {
        cells[i] = new Thunk(THUNK_INFO);
      }
      long a0 = MX.getThreadAllocatedBytes(tid);
      for (int i = 0; i < per; i++) {
        if (!cells[i].tryClaimUnevaluated(f)) {
          check("zero-update." + lane + ".claim", false, "w=" + w + " i=" + i);
          return;
        }
        cells[i].publish(shared);
      }
      updateDeltas[w] = MX.getThreadAllocatedBytes(tid) - a0;
      updateOk &= cells[per - 1].payload() == shared;
    }
    check("zero-update." + lane + ".final", updateOk, "payload mismatch");
    long updateMin = Math.min(updateDeltas[0], Math.min(updateDeltas[1], updateDeltas[2]));
    check("zero-update." + lane + ".zero-alloc", updateMin == 0,
        "deltas=" + updateDeltas[0] + "/" + updateDeltas[1] + "/" + updateDeltas[2]);

    // Fast indirection hit: re-enter an evaluated thunk. No frames are
    // pushed and no box is allocated for a Con indirectee.
    Fiber g = bareFiber();
    long[] indirectDeltas = new long[3];
    boolean indirectOk = true;
    for (int w = 0; w < 3; w++) {
      Thunk[] settled = new Thunk[per];
      for (int i = 0; i < per; i++) {
        settled[i] = new Thunk(THUNK_INFO);
        settled[i].publish(shared);
      }
      long b0 = MX.getThreadAllocatedBytes(tid);
      for (int i = 0; i < per; i++) {
        g.r[0] = settled[i];
        if (settled[i].enter(g) != Abi.RETURN || g.r[0] != shared) {
          check("zero-indirect." + lane + ".hit", false, "w=" + w + " i=" + i);
          return;
        }
      }
      indirectDeltas[w] = MX.getThreadAllocatedBytes(tid) - b0;
      indirectOk &= g.r[0] == shared;
    }
    check("zero-indirect." + lane + ".final", indirectOk, "value mismatch");
    long indirectMin =
        Math.min(indirectDeltas[0], Math.min(indirectDeltas[1], indirectDeltas[2]));
    check("zero-indirect." + lane + ".zero-alloc", indirectMin == 0,
        "deltas=" + indirectDeltas[0] + "/" + indirectDeltas[1] + "/" + indirectDeltas[2]);
  }

  // ------------------------------------------------- regression: steady twin

  /**
   * Self-timed steady-state twin: one claim {@code ->} publish {@code ->}
   * re-enter round per op on single-capability and multi-capability
   * lanes. Wall time is evidence only (shared-host nondeterminism);
   * allocation is the hard budget.
   */
  private static void checkSteady(boolean onlyLong) {
    for (boolean singleCap : new boolean[] {true, false}) {
      String lane = singleCap ? "single" : "multi";
      if (singleCap) {
        RtsSwitchPoints.resetForTests();
        RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
      } else {
        RtsSwitchPoints.resetForTests();
      }
      try {
        Con shared = wordCon(0x57EEDL);
        int warm = onlyLong ? 20_000 : 500;
        int rounds = onlyLong ? 200_000 : 20_000;
        Fiber f = bareFiber();
        Thunk[] prime = new Thunk[warm];
        for (int i = 0; i < warm; i++) {
          prime[i] = new Thunk(THUNK_INFO);
          prime[i].tryClaimUnevaluated(f);
          prime[i].publish(shared);
          f.r[0] = prime[i];
          if (prime[i].enter(f) != Abi.RETURN || f.r[0] != shared) {
            check("steady-" + lane + "-warm", false, "i=" + i);
            return;
          }
        }
        long tid = Thread.currentThread().threadId();
        long a0 = MX.getThreadAllocatedBytes(tid);
        long t0 = System.nanoTime();
        Object sink = null;
        for (int r = 0; r < rounds; r++) {
          Thunk t = new Thunk(THUNK_INFO);
          if (!t.tryClaimUnevaluated(f)) {
            check("steady-" + lane + "-claim", false, "r=" + r);
            return;
          }
          t.publish(shared);
          f.r[0] = t;
          if (t.enter(f) != Abi.RETURN) {
            check("steady-" + lane + "-enter", false, "r=" + r);
            return;
          }
          sink = f.r[0];
        }
        long dt = System.nanoTime() - t0;
        long a1 = MX.getThreadAllocatedBytes(tid);
        double perOp = dt / (double) rounds;
        double allocPerOp = (a1 - a0) / (double) rounds;
        System.out.println("ok b3-steady-wall-" + lane + " " + perOp + " ns/op");
        System.out.println("ok b3-steady-alloc-" + lane + " " + allocPerOp + " B/op");
        if (!onlyLong) {
          check("steady-" + lane + "-value", sink == shared, "sink=" + sink);
          // One small thunk shell per op plus zero protocol overhead: the
          // shell dominates, so the envelope is one flat cell.
          check("steady-" + lane + "-alloc-budget", allocPerOp <= 96.0,
              "alloc/op=" + allocPerOp);
        } else {
          // Hot indirection ring (long phase only): a small ring of
          // thunks published with plain (non-Con) values, re-entered
          // hundreds of thousands of times. Every hit funnels enter
          // straight into enterIndirectee — the hottest lazy re-entry
          // trajectory — so C2/Graal decide its inlining on a hot call
          // site (the PrintInlining proof leg observes this loop).
          hotIndirectionRing(lane);
        }
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  /**
   * Hot indirection-hit ring: {@code ring} thunks published with plain
   * values are re-entered {@code rounds} times on one fiber. Exercises
   * exactly the collapsed path (marker checks plus one unbox in
   * {@code enterIndirectee}); allocates nothing once warm.
   */
  private static void hotIndirectionRing(String lane) {
    int size = 64;
    int rounds = 300_000;
    Object[] values = new Object[size];
    Thunk[] ring = new Thunk[size];
    for (int i = 0; i < size; i++) {
      values[i] = Integer.valueOf(1_000_000 + i);
      ring[i] = new Thunk(THUNK_INFO);
      ring[i].publish(values[i]);
    }
    Fiber f = bareFiber();
    for (int i = 0; i < 10_000; i++) {
      Thunk t = ring[i & (size - 1)];
      f.r[0] = t;
      if (t.enter(f) != Abi.RETURN || f.r[0] != values[i & (size - 1)]) {
        check("ring-" + lane + "-warm", false, "i=" + i);
        return;
      }
    }
    long tid = Thread.currentThread().threadId();
    long a0 = MX.getThreadAllocatedBytes(tid);
    long t0 = System.nanoTime();
    Object sink = null;
    for (int r = 0; r < rounds; r++) {
      Thunk t = ring[r & (size - 1)];
      f.r[0] = t;
      if (t.enter(f) != Abi.RETURN) {
        check("ring-" + lane + "-enter", false, "r=" + r);
        return;
      }
      sink = f.r[0];
    }
    long dt = System.nanoTime() - t0;
    long a1 = MX.getThreadAllocatedBytes(tid);
    double perHit = dt / (double) rounds;
    double allocPerHit = (a1 - a0) / (double) rounds;
    System.out.println("ok b3-ring-wall-" + lane + " " + perHit + " ns/hit");
    System.out.println("ok b3-ring-alloc-" + lane + " " + allocPerHit + " B/hit");
    check("ring-" + lane + "-value", sink == values[(rounds - 1) & (size - 1)],
        "sink=" + sink);
    check("ring-" + lane + "-alloc-budget", allocPerHit <= 1.0,
        "alloc/hit=" + allocPerHit);
  }

  // ------------------------------------------------------------- positive (+)

  private static void positiveLegs() {
    String lane = RtsSwitchPoints.isSingleCarrierFast() ? "plain" : "acquire";
    singleCapEvaluate(lane);
    multiCapContend(lane);
    asyncRevertMidEval(lane);
    journalCheckpointRevert(lane);
    recursiveBlackhole(lane);
  }

  /** Full evaluate/publish/re-enter cycle conserves the value. */
  private static void singleCapEvaluate(String lane) {
    Con value = wordCon(0xE7A11L);
    ConstBody body = new ConstBody("b3-eval", value);
    Thunk t = new Thunk(body.entry());
    Fiber f = bareFiberSmall();
    f.pushInfo(Stop.frame(0, 0));
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("pos." + lane + ".eval-done", st == Abi.DONE, "st=" + st);
    check("pos." + lane + ".eval-once", body.count.get() == 1,
        "count=" + body.count.get());
    check("pos." + lane + ".eval-state", t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
    check("pos." + lane + ".eval-value", f.r[0] == value, "r0=" + f.r[0]);
    check("pos." + lane + ".eval-env-cleared", t.refCount() == 0,
        "refs=" + t.refCount());
    // A second force shares the indirection without re-running the body.
    Fiber g = bareFiberSmall();
    g.pushInfo(Stop.frame(0, 0));
    g.next = new EnterThunk(t).entry();
    int st2 = Dispatcher.run(g);
    check("pos." + lane + ".reenter-done", st2 == Abi.DONE, "st=" + st2);
    check("pos." + lane + ".reenter-shared",
        g.r[0] == value && body.count.get() == 1,
        "r0=" + g.r[0] + " count=" + body.count.get());
  }

  /** Racing claimants evaluate exactly once; every fiber sees one value. */
  private static void multiCapContend(String lane) {
    Con value = wordCon(0xACC355L);
    ConstBody body = new ConstBody("b3-contend", value) {
      @Override
      public int run(int label, Fiber f) {
        try {
          Thread.sleep(50);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        return super.run(label, f);
      }
    };
    Thunk t = new Thunk(body.entry());
    int n = 8;
    CountDownLatch ready = new CountDownLatch(n);
    CountDownLatch go = new CountDownLatch(1);
    AtomicInteger entered = new AtomicInteger();
    List<Thread> threads = new ArrayList<>();
    List<Fiber> fibers = new ArrayList<>();
    List<Integer> stati = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      Fiber f = bareFiberSmall();
      fibers.add(f);
      stati.add(null);
      final int idx = i;
      Thread th = new Thread(() -> {
        f.pushInfo(Stop.frame(0, 0));
        f.next = new EnterThunk(t).entry();
        ready.countDown();
        try {
          go.await(30, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        int st = Dispatcher.run(f);
        synchronized (stati) {
          stati.set(idx, st);
        }
        entered.incrementAndGet();
      }, "b3-contend-" + i);
      th.setDaemon(true);
      threads.add(th);
    }
    for (Thread th : threads) {
      th.start();
    }
    try {
      if (!ready.await(30, TimeUnit.SECONDS)) {
        check("pos." + lane + ".contend-ready", false, "rendezvous lost");
        return;
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("pos." + lane + ".contend-ready", false, "interrupted");
      return;
    }
    go.countDown();
    for (Thread th : threads) {
      try {
        th.join(60_000L);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      }
    }
    check("pos." + lane + ".contend-entered", entered.get() == n,
        "entered=" + entered.get());
    // Every non-winner either parked (BLOCK on the black hole) or arrived
    // after the publish (DONE already). A BLOCK fiber whose wake already
    // landed (blockedOn cleared by the publisher's postWake before this
    // thread resumes it) is the same state through the same resume path:
    // re-running shares the indirection. Resume every BLOCK fiber and
    // require DONE plus the single value.
    int parked = 0;
    int woken = 0;
    boolean allShared = true;
    for (int i = 0; i < n; i++) {
      Fiber f = fibers.get(i);
      Integer st = stati.get(i);
      if (st == null) {
        allShared = false;
        continue;
      }
      if (st == Abi.BLOCK) {
        if (f.blockedOn == t) {
          parked++;
        } else if (f.blockedOn == null) {
          woken++;
        } else {
          check("pos." + lane + ".contend-parked-" + i, false,
              "blockedOn=" + f.blockedOn);
          return;
        }
        int st2 = Dispatcher.run(f);
        synchronized (stati) {
          stati.set(i, st2);
        }
        st = st2;
      }
      if (st != Abi.DONE || f.r[0] != value) {
        allShared = false;
      }
    }
    check("pos." + lane + ".contend-losers-resumed", parked + woken > 0,
        "parked=" + parked + " woken=" + woken);
    check("pos." + lane + ".contend-single-eval", body.count.get() == 1,
        "count=" + body.count.get());
    check("pos." + lane + ".contend-all-shared", allShared,
        "stati=" + stati);
    check("pos." + lane + ".contend-indirect", t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
  }

  /**
   * Async owner death mid-evaluation: the black hole reverts to
   * UNEVALUATED (waiters woken to retry, INV-RTS-002) and the waiter
   * completes the evaluation itself.
   */
  private static void asyncRevertMidEval(String lane) {
    Con value = wordCon(0xA51FCL);
    ConstBody body = new ConstBody("b3-revert", value);
    Thunk t = new Thunk(body.entry());
    Fiber owner = bareFiberSmall();
    owner.pushInfo(Stop.frame(0, 0));
    owner.next = new EnterThunk(t).entry();
    // Run the owner only up to its black-hole claim: drive enter
    // directly instead of the full dispatcher.
    owner.r[0] = t;
    int claimSt = t.enter(owner);
    if (claimSt != Abi.CONTINUE) {
      check("pos." + lane + ".revert-claimed", false, "st=" + claimSt);
      return;
    }
    check("pos." + lane + ".revert-blackholed",
        t.stateAcquire() == Thunk.BLACKHOLE, "state=" + t.stateAcquire());
    // A waiter parks on the owner's black hole.
    Fiber waiter = bareFiberSmall();
    waiter.pushInfo(Stop.frame(0, 0));
    waiter.next = new EnterThunk(t).entry();
    int ws = Dispatcher.run(waiter);
    check("pos." + lane + ".revert-waiter-parks",
        ws == Abi.BLOCK && waiter.blockedOn == t,
        "st=" + ws + " blockedOn=" + waiter.blockedOn);
    // The owner dies asynchronously: its black holes revert (the same
    // witness-CAS path Fiber takes on owner death), waking the waiter.
    t.revertBlackhole();
    check("pos." + lane + ".revert-unevaluated",
        t.stateAcquire() == Thunk.UNEVALUATED, "state=" + t.stateAcquire());
    // The waiter retries, claims, evaluates, and publishes exactly once.
    waiter.next = new EnterThunk(t).entry();
    int ws2 = Dispatcher.run(waiter);
    check("pos." + lane + ".revert-waiter-completes", ws2 == Abi.DONE,
        "st=" + ws2);
    check("pos." + lane + ".revert-waiter-value", waiter.r[0] == value,
        "r0=" + waiter.r[0]);
    check("pos." + lane + ".revert-once", body.count.get() == 1,
        "count=" + body.count.get());
  }

  /** Journal checkpoint/revert across claim and publish (time travel). */
  private static void journalCheckpointRevert(String lane) {
    Con value = wordCon(0x7001L);
    Thunk t = new Thunk(new ConstBody("b3-jrnl", value).entry());
    ThunkRevertJournal jrnl = new ThunkRevertJournal();
    long seq = jrnl.sequence();
    jrnl.checkpoint(t);
    Fiber f = bareFiber();
    if (!t.tryClaimUnevaluated(f)) {
      check("pos." + lane + ".journal-claimed", false, "claim lost");
      return;
    }
    ThunkRevertJournal.RevertOutcome o1 = jrnl.revertTo(seq);
    check("pos." + lane + ".journal-revert-blackhole",
        o1.reverted == 1 && t.stateAcquire() == Thunk.UNEVALUATED,
        "reverted=" + o1.reverted + " state=" + t.stateAcquire());
    // Re-claim, publish, then revert: the indirection is irreversible
    // (a fence), never silently unpublished.
    ThunkRevertJournal jrnl2 = new ThunkRevertJournal();
    long seq2 = jrnl2.sequence();
    jrnl2.checkpoint(t);
    if (!t.tryClaimUnevaluated(f)) {
      check("pos." + lane + ".journal-reclaimed", false, "claim lost");
      return;
    }
    t.publish(value);
    ThunkRevertJournal.RevertOutcome o2 = jrnl2.revertTo(seq2);
    check("pos." + lane + ".journal-publish-fence",
        o2.irreversibleFences == 1 && t.payload() == value,
        "fences=" + o2.irreversibleFences + " payload=" + t.payload());
  }

  /** Entering your own black hole raises {@code <<loop>>}, never parks. */
  private static void recursiveBlackhole(String lane) {
    // Caught: the handler observes NonTermination, the body ran once, and
    // the updatee holds the re-raise for sharers.
    Thunk[] box = new Thunk[1];
    SelfEnter body = new SelfEnter(box);
    Thunk t = new Thunk(body.entry());
    box[0] = t;
    Fiber f = bareFiberSmall();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    if (!CatchFrame.push(f, h.entry(), Abi.UNMASKED)) {
      check("pos." + lane + ".loop-catch-push", false, "reserve failed");
      return;
    }
    f.next = new EnterThunk(t).entry();
    int st = Dispatcher.run(f);
    check("pos." + lane + ".loop-caught", st == Abi.DONE
        && h.got == RtsExceptions.nonTermination() && body.count == 1,
        "st=" + st + " got=" + h.got + " count=" + body.count);
    check("pos." + lane + ".loop-updatee-reraise",
        t.stateAcquire() == Thunk.INDIRECTION, "state=" + t.stateAcquire());
    // Uncaught: faults with NonTermination raised.
    Thunk[] box2 = new Thunk[1];
    SelfEnter body2 = new SelfEnter(box2);
    Thunk t2 = new Thunk(body2.entry());
    box2[0] = t2;
    Fiber g = bareFiberSmall();
    g.pushInfo(Stop.frame(0, 0));
    g.next = new EnterThunk(t2).entry();
    int st2 = Dispatcher.run(g);
    check("pos." + lane + ".loop-uncaught", st2 == Abi.FAULT
        && g.raised != null && g.raised.payload() == RtsExceptions.nonTermination(),
        "st=" + st2 + " raised=" + g.raised);
    // Another fiber's waiter still parks (no false loop detection).
    Thunk t3 = new Thunk(new SuspendBody().entry());
    Fiber owner = bareFiberSmall();
    owner.pushInfo(Stop.frame(0, 0));
    owner.next = new EnterThunk(t3).entry();
    int os = Dispatcher.run(owner);
    if (!(os == Abi.BLOCK && t3.stateAcquire() == Thunk.BLACKHOLE)) {
      check("pos." + lane + ".loop-owner-suspends", false, "st=" + os);
      return;
    }
    Fiber waiter = bareFiberSmall();
    waiter.pushInfo(Stop.frame(0, 0));
    waiter.next = new EnterThunk(t3).entry();
    int ws = Dispatcher.run(waiter);
    check("pos." + lane + ".loop-other-parks",
        ws == Abi.BLOCK && waiter.blockedOn == t3,
        "st=" + ws + " blockedOn=" + waiter.blockedOn);
  }

  // ------------------------------------------------------------- negative (-)

  private static void negativeLegs() {
    // Null subjects refuse loudly (never NullPointerException).
    try {
      ThunkClosureSizeOps.thunkSizeWords(null);
      check("neg.sizeops-null-refuses", false, "no throw");
    } catch (IllegalStateException e) {
      check("neg.sizeops-null-refuses",
          e.getMessage() != null && e.getMessage().contains("closureSize#"),
          "msg=" + e.getMessage());
    }

    // Non-UNEVALUATED carriers refuse: evaluated, black-holed, CAF.
    Con con = wordCon(9L);
    Thunk eval = new Thunk(THUNK_INFO);
    eval.publish(con);
    try {
      ThunkClosureSizeOps.thunkSizeWords(eval);
      check("neg.sizeops-evaluated-refuses", false, "no throw");
    } catch (IllegalStateException e) {
      check("neg.sizeops-evaluated-refuses", true, "");
    }
    Thunk bh = new Thunk(THUNK_INFO);
    if (!bh.tryClaimForTest()) {
      check("neg.sizeops-blackholed-refuses", false, "test claim lost");
    } else {
      try {
        ThunkClosureSizeOps.thunkSizeWords(bh);
        check("neg.sizeops-blackholed-refuses", false, "no throw");
      } catch (IllegalStateException e) {
        check("neg.sizeops-blackholed-refuses", true, "");
      }
      bh.revertBlackhole();
    }
    Thunk caf = Thunk.cafThunk(THUNK_INFO);
    try {
      ThunkClosureSizeOps.thunkSizeWords(caf);
      check("neg.sizeops-caf-refuses", false, "no throw");
    } catch (IllegalStateException e) {
      check("neg.sizeops-caf-refuses", true, "");
    }

    // The captured environment freezes once the thunk is entered.
    Thunk frozen = new Thunk(THUNK_INFO);
    Fiber f = bareFiber();
    if (!frozen.tryClaimUnevaluated(f)) {
      check("neg.env-freeze", false, "claim lost");
    } else {
      try {
        frozen.setEnvRef1(wordCon(1L));
        check("neg.env-freeze", false, "setEnv after claim accepted");
      } catch (IllegalStateException e) {
        check("neg.env-freeze", true, "");
      }
      frozen.publish(con);
      try {
        frozen.setEnvRef1(wordCon(2L));
        check("neg.env-freeze-published", false, "setEnv after publish accepted");
      } catch (IllegalStateException e) {
        check("neg.env-freeze-published", true, "");
      }
    }

    // A test claim is exclusive; revert restores UNEVALUATED exactly once.
    Thunk tc = new Thunk(THUNK_INFO);
    check("neg.test-claim-first", tc.tryClaimForTest(), "first claim lost");
    check("neg.test-claim-second-refused", !tc.tryClaimForTest(), "double claim won");
    check("neg.test-revert", tc.revertOwnerDeathForTest()
        && tc.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + tc.stateAcquire());
    check("neg.test-reclaim", tc.tryClaimForTest(), "reclaim lost");
    tc.revertBlackhole();

    // Double update: last writer wins, observers share the newest value.
    Thunk twice = new Thunk(THUNK_INFO);
    Con first = wordCon(41L);
    Con second = wordCon(42L);
    twice.publish(first);
    twice.publish(second);
    check("neg.double-update-last-wins",
        twice.payload() == second && twice.payloadIfIndirect() == second,
        "payload=" + twice.payload());
    Fiber ef = bareFiber();
    ef.r[0] = twice;
    check("neg.double-update-enter",
        twice.enter(ef) == Abi.RETURN && ef.r[0] == second,
        "r0=" + ef.r[0]);

    // A self-published thunk terminates (shares itself, never loops).
    Thunk cyc = new Thunk(THUNK_INFO);
    cyc.publish(cyc);
    Fiber cf = bareFiber();
    cf.r[0] = cyc;
    int cst = cyc.enter(cf);
    check("neg.self-cycle-terminates",
        cst == Abi.RETURN && cf.r[0] == cyc, "st=" + cst + " r0=" + cf.r[0]);

    // Entering your own black hole raises instead of parking forever.
    Thunk own = new Thunk(THUNK_INFO);
    Fiber of = bareFiber();
    of.r[0] = own;
    int ost = own.enter(of);
    if (ost != Abi.CONTINUE) {
      check("neg.own-claim", false, "st=" + ost);
    } else {
      of.r[0] = own;
      long t0 = System.nanoTime();
      int ost2 = own.enter(of);
      long dt = System.nanoTime() - t0;
      check("neg.own-blackhole-raises",
          ost2 == Abi.RAISE && of.raised != null
              && of.raised.payload() == RtsExceptions.nonTermination(),
          "st=" + ost2 + " raised=" + of.raised);
      check("neg.own-blackhole-prompt", dt < 5_000_000_000L, "dt=" + dt);
    }

    // A synchronous failure publishes a shared re-raise: every forcer
    // observes the same exception and the body never re-runs.
    HsException boom = new HsException("b3-boom", wordCon(7L));
    AtomicInteger raiseCount = new AtomicInteger();
    ConstBody rbody = new ConstBody("b3-raise", null) {
      @Override
      public int run(int label, Fiber ff) {
        raiseCount.incrementAndGet();
        return ff.raise(boom);
      }
    };
    Thunk rt = new Thunk(rbody.entry());
    Fiber rf = bareFiberSmall();
    rf.pushInfo(Stop.frame(0, 0));
    RecordingHandler rh = new RecordingHandler();
    if (!CatchFrame.push(rf, rh.entry(), Abi.UNMASKED)) {
      check("neg.raise-push", false, "reserve failed");
      return;
    }
    rf.next = new EnterThunk(rt).entry();
    int rst = Dispatcher.run(rf);
    // Catch delivers the exception payload (a Con here), exactly like the
    // NonTermination probe in BlackholeLoopCheck.
    check("neg.raise-caught", rst == Abi.DONE && rh.got == boom.payload(),
        "st=" + rst + " got=" + rh.got);
    check("neg.raise-updates", rt.stateAcquire() == Thunk.INDIRECTION,
        "state=" + rt.stateAcquire());
    Fiber rf2 = bareFiberSmall();
    rf2.pushInfo(Stop.frame(0, 0));
    RecordingHandler rh2 = new RecordingHandler();
    if (!CatchFrame.push(rf2, rh2.entry(), Abi.UNMASKED)) {
      check("neg.raise-push2", false, "reserve failed");
      return;
    }
    rf2.next = new EnterThunk(rt).entry();
    int rst2 = Dispatcher.run(rf2);
    check("neg.raise-shared", rst2 == Abi.DONE && rh2.got == boom.payload()
        && raiseCount.get() == 1,
        "st=" + rst2 + " got=" + rh2.got + " count=" + raiseCount.get());
  }

  // ------------------------------------------------- neighbors (retained
  // thunk/indirection coverage)

  private static void neighborLegs() {
    // In-JVM retained checks most adjacent to this slice. Wider Wave*Thunk*
    // and Blocking coverage runs from the python triad as separate JVMs.
    try {
      int n = ThunkFusedIndirectionPeekCheck.run();
      check("neighbors-fused-peek", n == 0, "legs=" + n);
    } catch (Throwable t) {
      check("neighbors-fused-peek", false, t.toString());
    }
    // Wave33O's own suite is default-mode-only: it fails identically on the
    // pristine tree under allowUserFfi (verified via git-show baseline), so
    // that one main is skipped there; the python triad still runs the
    // full default-mode suite plus the mode-clean neighbors per mode.
    if ("true".equals(System.getProperty("ghcjvm.allowUserFfi"))) {
      check("neighbors-wave33o-ffi-mode-skip", true, "");
    } else {
      runNeighborMain("neighbors-wave33o",
          "ghcjvm.rts.Wave33OThunkUnwrapAndPublishFastCheck");
    }
    runNeighborMain("neighbors-claim-reserve",
        "ghcjvm.rts.ThunkClaimReserveFailureCheck");
  }

  private static void runNeighborMain(String name, String cls) {
    try {
      Class<?> c = Class.forName(cls);
      java.lang.reflect.Method m = c.getMethod("main", String[].class);
      m.invoke(null, (Object) new String[0]);
      check(name, true, "");
    } catch (Throwable t) {
      Throwable cause = t instanceof java.lang.reflect.InvocationTargetException
          ? t.getCause() : t;
      check(name, false, String.valueOf(cause));
    }
  }
}
