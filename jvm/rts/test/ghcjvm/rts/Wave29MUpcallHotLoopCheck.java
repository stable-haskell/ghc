// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 29M Gate-1: per-callback overhead elimination on the
 * {@code ffi-downcall-upcall:callback} hot loop.
 *
 * <p>Covers: steady-state zero-RMW stdio entry (P2-5 exact: false-&gt;true still
 * bumps, dirty stays put, C-downcall-inside still drains on exit), nested
 * re-entrant callbacks on distinct sessions/fibers, the C-finalizer re-entry
 * guard (refusal + depth-0 pass-through), the inline Stop pop on the
 * {@code $direct} RETURN path, zero stale refs in {@code r[]}/{@code rs[]},
 * word-lane safety across pooled reuse, and waiter release through checkin
 * ({@code ackThrowers} with a live throwTo sender).
 *
 * <p>Output contract: every line starts with {@code ok } on success; a failure
 * prints {@code FAIL ...} and {@link #run} returns nonzero. Run in BOTH
 * default and {@code -Dghcjvm.fastRuntime=true} modes: direct-hit assertions
 * only hold in fast mode (like Wave29K); every other section holds in both.
 */
public final class Wave29MUpcallHotLoopCheck {
  private Wave29MUpcallHotLoopCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println(
        (ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      cleanEntryBumpsOnce();
    } catch (Throwable t) {
      check("w29m-clean-ran", false, String.valueOf(t));
    }
    try {
      steadyStateZeroBump();
    } catch (Throwable t) {
      check("w29m-steady-ran", false, String.valueOf(t));
    }
    try {
      dirtyStartWithInnerMarks();
    } catch (Throwable t) {
      check("w29m-dirty-ran", false, String.valueOf(t));
    }
    try {
      nestedDistinctSessions();
    } catch (Throwable t) {
      check("w29m-nested-ran", false, String.valueOf(t));
    }
    try {
      zeroStaleRefs();
    } catch (Throwable t) {
      check("w29m-stale-ran", false, String.valueOf(t));
    }
    try {
      wordLaneSafety();
    } catch (Throwable t) {
      check("w29m-wordlane-ran", false, String.valueOf(t));
    }
    try {
      stopInlinePop();
    } catch (Throwable t) {
      check("w29m-inline-ran", false, String.valueOf(t));
    }
    try {
      ackThrowersWaiter();
    } catch (Throwable t) {
      check("w29m-ack-ran", false, String.valueOf(t));
    }
    try {
      finalizerGuard();
    } catch (Throwable t) {
      check("w29m-finalizer-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    System.out.println(
        "wave29m-upcall-hotloop: " + (n == 0 ? "all checks passed" : "FAILURES " + FAILURES));
    if (n != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- test closures

  private static final Info BOX_WORD_INFO =
      Info.constructor("W29MBoxW", 1, new byte[] {Abi.REP_WORD});

  /** Pure 1-arg echo with {@code $direct} (the steady-state callback shape). */
  public static final class EchoCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return b0$direct(f, f.r[0]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      f.r[0] = r0;
      return Abi.RETURN;
    }
  }

  private static final EchoCode ECHO = new EchoCode();
  private static final Info ECHO_INFO =
      Info.blockWithFormal(ECHO, 0, Abi.FUNCTION, "w29m-echo", 0, 1, 1, 0, 1);

  /** Generic-only echo (no {@code $direct}: identical path in both modes). */
  public static final class GenericEchoCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final GenericEchoCode GENERIC_ECHO = new GenericEchoCode();
  private static final Info GENERIC_ECHO_INFO =
      Info.blockWithFormal(GENERIC_ECHO, 0, Abi.FUNCTION, "w29m-generic-echo", 0, 1, 1, 0, 1);

  /** IO-shaped callback that marks C stdio twice (a C downcall inside). */
  public static final class DoubleMarkCode extends Code {
    static long calls;

    @Override
    public int run(int label, Fiber f) {
      return b0$direct(f, f.r[0]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      calls++;
      // Two unconditional bumps, exactly like a C downcall's pre+post marks.
      MallocOps.markCStdioDirty();
      MallocOps.markCStdioDirty();
      f.r[0] = Con.of0(0);
      return Abi.RETURN;
    }
  }

  private static final DoubleMarkCode DOUBLE_MARK = new DoubleMarkCode();
  private static final Info DOUBLE_MARK_INFO =
      Info.blockWithFormal(DOUBLE_MARK, 0, Abi.FUNCTION, "w29m-double-mark", 0, 1, 2, 0, 1);

  /** Inner echo for the nesting probe: records the fiber it ran on. */
  static Fiber innerSeen;
  static boolean innerInUse;

  public static final class InnerCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      innerSeen = DeviceErrno.BOUND.get();
      innerInUse = MallocOps.pooledUpcallInUseForTest();
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final InnerCode INNER = new InnerCode();
  private static final Info INNER_INFO =
      Info.blockWithFormal(INNER, 0, Abi.FUNCTION, "w29m-inner", 0, 1, 1, 0, 1);

  /** Outer callback: re-enters Haskell mid-flight on a nested session. */
  static Fiber outerSeen;
  static boolean outerInUse;
  static Object innerArg;

  public static final class OuterCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      outerSeen = DeviceErrno.BOUND.get();
      outerInUse = MallocOps.pooledUpcallInUseForTest();
      Object r = MallocOps.evalUpcallForTest(Pap.ofFunction(INNER_INFO), new Object[] {innerArg});
      f.r[0] = r;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final OuterCode OUTER = new OuterCode();
  private static final Info OUTER_INFO =
      Info.blockWithFormal(OUTER, 0, Abi.FUNCTION, "w29m-outer", 0, 1, 1, 0, 1);

  // ---------------------------------------------------------- stdio sections

  private static void cleanEntryBumpsOnce() {
    MallocOps.flushCStdioIfNeeded();
    check("w29m-clean-start", !MallocOps.isCStdioDirty(), "not clean");
    long d0 = MallocOps.stdioDirtyCount();
    Con.W1 arg = new Con.W1(BOX_WORD_INFO, 41L);
    Object res = MallocOps.evalUpcallForTest(Pap.ofFunction(ECHO_INFO), new Object[] {arg});
    check("w29m-clean-echo", res == arg, "got " + res);
    // The false -> true transition still bumps exactly once (Wave29J parity).
    check(
        "w29m-clean-delta-1",
        MallocOps.stdioDirtyCount() == d0 + 1,
        "delta=" + (MallocOps.stdioDirtyCount() - d0));
    check("w29m-clean-dirty", MallocOps.isCStdioDirty(), "entry mark lost");
    MallocOps.flushCStdioIfNeeded();
    check("w29m-clean-drained", !MallocOps.isCStdioDirty(), "still dirty");
  }

  private static long flushCalls() throws Exception {
    Field f = MallocOps.class.getDeclaredField("cStdioFlushCalls");
    f.setAccessible(true);
    return f.getLong(null);
  }

  private static void steadyStateZeroBump() throws Exception {
    MallocOps.flushCStdioIfNeeded();
    Pap echoPap = Pap.ofFunction(ECHO_INFO);
    MallocOps.retireUpcallPoolForTest();
    // Warmup from clean: exactly one bump for the false -> true transition.
    Con.W1 warm = new Con.W1(BOX_WORD_INFO, 1L);
    Object warmed = MallocOps.evalUpcallForTest(echoPap, new Object[] {warm});
    check("w29m-steady-warm", warmed == warm, "got " + warmed);
    check("w29m-steady-dirty", MallocOps.isCStdioDirty(), "entry mark lost");
    long d0 = MallocOps.stdioDirtyCount();
    long f0 = flushCalls();
    int n = 1_000;
    for (int i = 0; i < n; i++) {
      Con.W1 arg = new Con.W1(BOX_WORD_INFO, i);
      Object res = MallocOps.evalUpcallForTest(echoPap, new Object[] {arg});
      if (res != arg) {
        check("w29m-steady-echo-" + i, false, "got " + res);
        return;
      }
    }
    check("w29m-steady-echo-1k", true, null);
    // Dirty on entry: zero atomic RMW across the whole steady run.
    check(
        "w29m-steady-zero-bump",
        MallocOps.stdioDirtyCount() == d0,
        "delta=" + (MallocOps.stdioDirtyCount() - d0));
    check("w29m-steady-still-dirty", MallocOps.isCStdioDirty(), "dirty flag lost");
    check("w29m-steady-zero-flush", flushCalls() == f0, "flushes=" + (flushCalls() - f0));
    check(
        "w29m-steady-parked",
        MallocOps.pooledUpcallFiberForTest() != null && !MallocOps.pooledUpcallInUseForTest(),
        "pool not parked");
  }

  private static void dirtyStartWithInnerMarks() throws Exception {
    Pap markPap = Pap.ofFunction(DOUBLE_MARK_INFO);
    Con.W1 targ = new Con.W1(BOX_WORD_INFO, 7L);
    // From clean: entry (+1) + two inner downcall marks (+2), then exit
    // observes the changed sequence and drains.
    MallocOps.flushCStdioIfNeeded();
    long d0 = MallocOps.stdioDirtyCount();
    long callsBefore = DoubleMarkCode.calls;
    long f0 = flushCalls();
    Object res = MallocOps.evalUpcallForTest(markPap, new Object[] {targ});
    check("w29m-dirty-result", res instanceof Con, "got " + res);
    check("w29m-dirty-ran", DoubleMarkCode.calls == callsBefore + 1, "not run");
    check(
        "w29m-dirty-delta-3",
        MallocOps.stdioDirtyCount() == d0 + 3,
        "delta=" + (MallocOps.stdioDirtyCount() - d0));
    check("w29m-dirty-drained", !MallocOps.isCStdioDirty(), "still dirty");
    check(
        "w29m-dirty-flush-bounded", flushCalls() - f0 <= 1, "flushes=" + (flushCalls() - f0));
    // From dirty with inner marks: entry adds nothing, exit still drains.
    MallocOps.markCStdioDirty();
    MallocOps.markCStdioDirty();
    check("w29m-redirty-start", MallocOps.isCStdioDirty(), "not dirty");
    long d1 = MallocOps.stdioDirtyCount();
    Object res2 = MallocOps.evalUpcallForTest(markPap, new Object[] {targ});
    check("w29m-redirty-result", res2 instanceof Con, "got " + res2);
    check(
        "w29m-redirty-delta-2",
        MallocOps.stdioDirtyCount() == d1 + 2,
        "delta=" + (MallocOps.stdioDirtyCount() - d1));
    check("w29m-redirty-drained", !MallocOps.isCStdioDirty(), "still dirty");
  }

  // ---------------------------------------------------------- nesting

  private static void nestedDistinctSessions() {
    MallocOps.retireUpcallPoolForTest();
    outerSeen = null;
    innerSeen = null;
    innerArg = new Con.W1(BOX_WORD_INFO, 0x5A5AL);
    Con.W1 outerArg = new Con.W1(BOX_WORD_INFO, 0xA5A5L);
    Object res =
        MallocOps.evalUpcallForTest(Pap.ofFunction(OUTER_INFO), new Object[] {outerArg});
    check("w29m-nested-result", res == innerArg, "got " + res);
    check("w29m-nested-outer-held", outerInUse, "outer did not hold the pool");
    check("w29m-nested-inner-held", innerInUse, "inner did not nest under the pool");
    check(
        "w29m-nested-distinct-fibers",
        outerSeen != null && innerSeen != null && outerSeen != innerSeen,
        "outer=" + outerSeen + " inner=" + innerSeen);
    check(
        "w29m-nested-parked",
        MallocOps.pooledUpcallFiberForTest() != null && !MallocOps.pooledUpcallInUseForTest(),
        "pool not returned");
    // The pool heals: a plain callback reuses the fiber after nesting.
    Con.W1 healArg = new Con.W1(BOX_WORD_INFO, 9L);
    Object healed =
        MallocOps.evalUpcallForTest(Pap.ofFunction(ECHO_INFO), new Object[] {healArg});
    check("w29m-nested-healed", healed == healArg, "got " + healed);
  }

  // ---------------------------------------------------------- retention

  private static boolean allNull(Object[] bank) {
    for (Object o : bank) {
      if (o != null) {
        return false;
      }
    }
    return true;
  }

  private static void zeroStaleRefs() {
    // Direct unit: pushes then full pops leave rhw > 0; the bounded clear
    // of [0, rhw) reaches every possibly-stale slot.
    Fiber f = new Fiber(1000, 1000, false);
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    f.pushR(a);
    f.pushR(b);
    f.pushR(c);
    f.popR();
    f.popR();
    f.popR();
    // A stale slot below the high-water mark (the region the bounded clear
    // covers) is scrubbed; the gate still accepts the empty stack.
    f.rs[1] = new Object();
    check("w29m-stale-reuse", f.resetForUpcallPoolReuse(), "gate refused empty stack");
    check("w29m-stale-r-null", allNull(f.r), "register bank retains closures");
    check("w29m-stale-rs-null", allNull(f.rs), "stack bank retains closures");
    check(
        "w29m-stale-triple",
        f.retAddrOwner == null && !f.hasUnboxedAddrReturn,
        "addr triple retained");
    check(
        "w29m-stale-park",
        f.parkR0 == null && f.parkR1 == null && f.savedR == null,
        "park slots retained");
    // Word lane: skipped outside checking mode (no GC roots there).
    f.w[7] = 0x123456789ABCDEFL;
    check("w29m-wordlane-reuse", f.resetForUpcallPoolReuse(), "gate refused idle fiber");
    check("w29m-wordlane-kept", f.w[7] == 0x123456789ABCDEFL, "w=" + f.w[7]);
    // Checking mode keeps the zeroed lane (releaseDoneStorage parity).
    Fiber checked = new Fiber(1000, 1000, true);
    checked.w[3] = 77L;
    checked.pushR(new Object());
    checked.popR();
    check("w29m-checking-reuse", checked.resetForUpcallPoolReuse(), "gate refused");
    check("w29m-checking-w-zero", checked.w[3] == 0L, "w=" + checked.w[3]);
    check("w29m-checking-rs-null", allNull(checked.rs), "stack bank retains closures");
    // The gate still refuses a non-empty stack (exact legacy release path).
    Fiber busy = new Fiber(1000, 1000, false);
    busy.pushR(new Object());
    check("w29m-gate-nonempty", !busy.resetForUpcallPoolReuse(), "gate accepted live stack");
  }

  private static void wordLaneSafety() {
    MallocOps.retireUpcallPoolForTest();
    Pap echoPap = Pap.ofFunction(ECHO_INFO);
    Pap genericPap = Pap.ofFunction(GENERIC_ECHO_INFO);
    Con.W1 warm = new Con.W1(BOX_WORD_INFO, 0L);
    MallocOps.evalUpcallForTest(echoPap, new Object[] {warm});
    Fiber idle = MallocOps.pooledUpcallFiberForTest();
    check("w29m-wordlane-parked", idle != null, "no pool fiber");
    if (idle == null) {
      return;
    }
    // Poison the whole word lane while idle: no callback may read a word
    // register before writing it, so every result must stay exact.
    java.util.Arrays.fill(idle.w, 0xDEADBEEFDEADBEEFL);
    for (int i = 0; i < 100; i++) {
      Con.W1 arg = new Con.W1(BOX_WORD_INFO, i);
      Object res = MallocOps.evalUpcallForTest(echoPap, new Object[] {arg});
      if (res != arg) {
        check("w29m-wordlane-echo-" + i, false, "got " + res);
        return;
      }
    }
    for (int i = 0; i < 100; i++) {
      Con.W1 arg = new Con.W1(BOX_WORD_INFO, -i);
      Object res = MallocOps.evalUpcallForTest(genericPap, new Object[] {arg});
      if (res != arg) {
        check("w29m-wordlane-generic-" + i, false, "got " + res);
        return;
      }
    }
    check("w29m-wordlane-200-exact", true, null);
    Fiber after = MallocOps.pooledUpcallFiberForTest();
    boolean regsClear = after != null && allNull(after.r) && allNull(after.rs);
    check("w29m-wordlane-no-retain", regsClear, "pool fiber retains closures");
    check(
        "w29m-wordlane-depths",
        after != null && after.stackDepthWords() == 0 && after.stackDepthRefs() == 0,
        "stack not reset");
  }

  // ---------------------------------------------------------- inline Stop pop

  private static void stopInlinePop() {
    boolean fast = Scheduler.isFastRuntime();
    MallocOps.retireUpcallPoolForTest();
    MallocOps.resetUpcallPoolStatsForTest();
    Pap echoPap = Pap.ofFunction(ECHO_INFO);
    int n = 500;
    for (int i = 0; i < n; i++) {
      Con.W1 arg = new Con.W1(BOX_WORD_INFO, i * 3 + 1);
      Object res = MallocOps.evalUpcallForTest(echoPap, new Object[] {arg});
      if (res != arg) {
        check("w29m-inline-echo-" + i, false, "got " + res);
        return;
      }
    }
    check("w29m-inline-echo-500", true, null);
    if (fast) {
      check(
          "w29m-inline-direct-hits",
          MallocOps.upcallDirectHitsForTest() == n,
          "direct=" + MallocOps.upcallDirectHitsForTest());
      // Every direct RETURN carried only our Stop frame: popped inline,
      // never through runApplyStatus + Dispatcher.
      check(
          "w29m-inline-pops",
          MallocOps.upcallInlinePopsForTest() == n,
          "inline=" + MallocOps.upcallInlinePopsForTest());
    } else {
      // The drain gate may or may not engage here: only the consistency
      // invariant holds (an inline pop implies a direct hit).
      check(
          "w29m-inline-generic-consistent",
          MallocOps.upcallInlinePopsForTest() <= MallocOps.upcallDirectHitsForTest(),
          "inline="
              + MallocOps.upcallInlinePopsForTest()
              + " direct="
              + MallocOps.upcallDirectHitsForTest());
      System.out.println("ok w29m-inline-direct-skipped (needs -Dghcjvm.fastRuntime=true)");
    }
    Fiber idle = MallocOps.pooledUpcallFiberForTest();
    check(
        "w29m-inline-stack-empty",
        idle != null && idle.stackDepthWords() == 0 && idle.stackDepthRefs() == 0,
        "stack not reset");
  }

  // ---------------------------------------------------------- waiter release

  private static void ackThrowersWaiter() throws Exception {
    MallocOps.retireUpcallPoolForTest();
    Pap echoPap = Pap.ofFunction(ECHO_INFO);
    Con.W1 warm = new Con.W1(BOX_WORD_INFO, 2L);
    MallocOps.evalUpcallForTest(echoPap, new Object[] {warm});
    Fiber sub = MallocOps.pooledUpcallFiberForTest();
    check("w29m-ack-parked", sub != null, "no pool fiber");
    if (sub == null) {
      return;
    }
    Scheduler ss = sub.scheduler;
    // Force the locked ackThrowers path in both modes (a direct-linked
    // waiter alone does not flip throwToEverUsed).
    Field everUsed = Scheduler.class.getDeclaredField("throwToEverUsed");
    everUsed.setAccessible(true);
    everUsed.setBoolean(ss, true);
    Fiber sender = ss.newFiber(0);
    sender.blockedOn = sub;
    sender.state = FiberState.BLOCKED;
    ss.linkDirectThrowToWait(sub, sender);
    check("w29m-ack-waiter-linked", ss.throwToWaitIndex.hasWaiters(sub), "no waiter");
    Con.W1 arg = new Con.W1(BOX_WORD_INFO, 11L);
    Object res = MallocOps.evalUpcallForTest(echoPap, new Object[] {arg});
    check("w29m-ack-result", res == arg, "got " + res);
    // Checkin observed the waiter and took the exact legacy ack path.
    check("w29m-ack-index-drained", !ss.throwToWaitIndex.hasWaiters(sub), "waiter left");
    check("w29m-ack-index-empty", ss.throwToWaitIndex.isEmpty(), "index not empty");
    check("w29m-ack-sender-unpinned", sender.blockedOn == null, "pinned=" + sender.blockedOn);
    check("w29m-ack-sender-ready", sender.state == FiberState.READY, "state=" + sender.state);
    check(
        "w29m-ack-parked",
        MallocOps.pooledUpcallFiberForTest() == sub && !MallocOps.pooledUpcallInUseForTest(),
        "pool not returned");
    // Cleanup: the released test sender never runs on this scheduler.
    synchronized (RtsLock.LOCK) {
      while (ss.caps.get(0).runq.remove(sender)) {
        // Drop every (possibly duplicated) runq edge.
      }
    }
    sender.state = FiberState.DONE;
  }

  // ---------------------------------------------------------- finalizer guard

  private static void finalizerGuard() throws Exception {
    // The depth counter is paired around the single C-finalizer site:
    // steady callbacks must observe zero (otherwise the entry probe would
    // degrade to a ThreadLocal lookup every callback).
    Field depthF = MallocOps.class.getDeclaredField("C_FINALIZER_DEPTH");
    depthF.setAccessible(true);
    AtomicInteger depth = (AtomicInteger) depthF.get(null);
    check("w29m-finalizer-depth-zero", depth.get() == 0, "depth=" + depth.get());
    // The refusal path calls System.exit: exercise it in child JVMs.
    childProbe("refuse", 1, true);
    childProbe("depthZeroPass", 0, false);
  }

  private static void childProbe(String mode, int wantExit, boolean wantFinalizerErr)
      throws Exception {
    String javaBin =
        System.getProperty("java.home")
            + java.io.File.separator
            + "bin"
            + java.io.File.separator
            + "java";
    String cp = System.getProperty("java.class.path");
    ProcessBuilder pb =
        new ProcessBuilder(
            javaBin,
            "--enable-native-access=ALL-UNNAMED",
            "-Xmx256m",
            "-cp",
            cp,
            "ghcjvm.rts.Wave29MUpcallHotLoopCheck$FinalizerProbe",
            mode);
    pb.redirectOutput(ProcessBuilder.Redirect.PIPE);
    pb.redirectError(ProcessBuilder.Redirect.PIPE);
    Process p = pb.start();
    byte[] err = p.getErrorStream().readAllBytes();
    byte[] out = p.getInputStream().readAllBytes();
    boolean exited = p.waitFor(60, TimeUnit.SECONDS);
    check("w29m-finalizer-" + mode + "-exit", exited, "child hung");
    if (!exited) {
      p.destroyForcibly();
      return;
    }
    check(
        "w29m-finalizer-" + mode + "-code",
        p.exitValue() == wantExit,
        "exit=" + p.exitValue() + " out=" + new String(out));
    String errText = new String(err);
    check(
        "w29m-finalizer-" + mode + "-stderr",
        wantFinalizerErr == errText.contains("finalizer"),
        "stderr=" + errText);
  }

  /**
   * Child-JVM probe for the C-finalizer re-entry guard (the refusal path
   * calls {@code System.exit}, so it cannot run in-process).
   */
  public static final class FinalizerProbe {
    public static void main(String[] args) throws Exception {
      String mode = args.length > 0 ? args[0] : "";
      Field depthF = MallocOps.class.getDeclaredField("C_FINALIZER_DEPTH");
      depthF.setAccessible(true);
      AtomicInteger depth = (AtomicInteger) depthF.get(null);
      Field tlF = MallocOps.class.getDeclaredField("IN_C_FINALIZER");
      tlF.setAccessible(true);
      @SuppressWarnings("unchecked")
      ThreadLocal<Boolean> inCFinalizer = (ThreadLocal<Boolean>) tlF.get(null);
      if ("refuse".equals(mode)) {
        // A C finalizer in flight on this carrier: the upcall must refuse.
        depth.incrementAndGet();
        inCFinalizer.set(Boolean.TRUE);
        Object res = MallocOps.evalUpcallForTest(Con.of0(7), new Object[0]);
        System.out.println("UNREACHABLE res=" + res);
        System.exit(2);
      } else if ("depthZeroPass".equals(mode)) {
        // Stale ThreadLocal flag alone (depth zero) must NOT refuse: the
        // static probe skips the lookup on the steady path.
        inCFinalizer.set(Boolean.TRUE);
        try {
          Object res = MallocOps.evalUpcallForTest(Con.of0(7), new Object[0]);
          System.exit(res instanceof Con ? 0 : 3);
        } finally {
          inCFinalizer.set(Boolean.FALSE);
        }
      } else {
        System.exit(4);
      }
    }
  }
}
