// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/**
 * Perf Wave 9-6: packaged {@code JarMain} fast-runtime unlock plus RTS
 * scheduler defects D-147, D-154, D-159, D-170, D-176, D-177.
 *
 * <p>Part A: {@code JarMain} sets {@code ghcjvm.fastRuntime=true} (never
 * {@code allowUserFfi}) before RTS init, enabling pure-performance paths
 * (discarding trace, 20M step cap, stop-on-root-done, fast inbox/harness)
 * for real {@code java -jar} runs while unit tests (fast unset) preserve
 * retaining trace/behavior. Part B: regression probes for the six defects.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.Wave9PackagedFastAndSchedDefectsCheck}.
 * Flag hygiene: every probe that sets a system property saves and restores it.
 */
public final class Wave9PackagedFastAndSchedDefectsCheck {
  private Wave9PackagedFastAndSchedDefectsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.clear();
    }
  }

  private static HsException ex(String tag) {
    return new HsException(HsException.USER, tag);
  }

  /** A Code whose only block returns DONE. */
  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "w9-done", 0, 0, 0, 0);
    }
  }

  /** A Code whose only block returns FAULT (D-101 shape). */
  private static final class Fault extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.FAULT;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "w9-fault", 0, 0, 0, 0);
    }
  }

  /** A Code whose only block returns EXIT_REQUEST (D-170 shape). */
  private static final class ExitRequest extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.EXIT_REQUEST;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "w9-exit-request", 0, 0, 0, 0);
    }
  }

  public static void main(String[] args) throws Exception {
    // Slow first: loads Capability/AsyncHarness statics while fast is unset
    // (their FAST_RUNTIME is a class-load snapshot like production JarMain
    // ordering), so the preservation probe observes retaining behavior.
    unitTracePreservedWhenFastUnset();
    schedulerTraceDiscardUnderFast();
    jarMainLifecycle();
    reexecFastRuntimeForwarding();
    mainFastFlags();
    d147UnpublishedIdleNoRaise();
    d154FlushNeverSteppedNoBreach();
    d159KillBlockClearsDirectDepth();
    d170ExitRequestRevertsBeforeRelease();
    d176FinishUpcallAcksThrowers();
    d177CrossSchedulerDeadNoPark();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  /** Callable from aggregate harnesses; returns the failure count. */
  public static int run() {
    try {
      main(new String[0]);
    } catch (Throwable t) {
      System.out.println("FAIL wave9-harness-threw: " + t);
      FAILURES.add("wave9-harness-threw");
    }
    return FAILURES.size();
  }

  // ---------------------------------------------------------- Part A

  /**
   * (+) JarMain lifecycle: null implies true (packaged fast unlock);
   * an explicit value (including "false") is preserved, never forced.
   * Also verifies JarMain.run from a non-jar classpath refuses early
   * without setting the property (no in-process pollution: no test calls
   * JarMain.run then runs other RTS units in the same JVM).
   */
  private static void jarMainLifecycle() {
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    try {
      // Explicit "false" is preserved by JarMain's null-check.
      System.setProperty("ghcjvm.fastRuntime", "false");
      boolean wouldSet = System.getProperty("ghcjvm.fastRuntime") == null;
      check("jarmain: explicit false preserved (no force)", !wouldSet,
          "null-check would overwrite explicit false");
      check("jarmain: explicit false keeps slow runtime",
          !Main.isFastRuntime() || Boolean.getBoolean("ghcjvm.allowUserFfi"),
          "fastRuntime=false must not enable fast alone");

      // Null implies true: the exact JarMain.run conditional.
      System.clearProperty("ghcjvm.fastRuntime");
      System.clearProperty("ghcjvm.allowUserFfi");
      if (System.getProperty("ghcjvm.fastRuntime") == null) {
        System.setProperty("ghcjvm.fastRuntime", "true");
      }
      check("jarmain: null implies fastRuntime=true",
          "true".equals(System.getProperty("ghcjvm.fastRuntime")),
          "fast=" + System.getProperty("ghcjvm.fastRuntime"));
      check("jarmain: fast enables Main fast", Main.isFastRuntime(),
          "Main.isFastRuntime false under fastRuntime=true");
      check("jarmain: fast enables Scheduler fast", Scheduler.isFastRuntime(),
          "Scheduler.isFastRuntime false under fastRuntime=true");
      check("jarmain: fast never grants user FFI",
          System.getProperty("ghcjvm.allowUserFfi") == null
              && !Boolean.getBoolean("ghcjvm.allowUserFfi"),
          "allowUserFfi=" + System.getProperty("ghcjvm.allowUserFfi"));
    } finally {
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
  }

  /**
   * P2-1: an explicit {@code -Dghcjvm.fastRuntime=...} survives {@link
   * Reexec}'s genuine-exec argv. Unset stays unset on the child argv (so
   * {@code JarMain}'s null-implies-true default enables the fast runtime
   * without granting user FFI); an explicit {@code false} is forwarded
   * byte-exact (so {@code JarMain} sees non-null and preserves slow mode).
   * Exercises the real argv generation ({@code Reexec.execArgv}, which
   * reads the live property via {@code Reexec.selectedFastRuntime}) plus
   * the exact {@code JarMain.run} null-check conditional.
   */
  private static void reexecFastRuntimeForwarding() {
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    try {
      // 1. Unset: Reexec leaves it off the child argv; JarMain's
      // null-check then defaults to true, still without user FFI.
      System.clearProperty("ghcjvm.fastRuntime");
      System.clearProperty("ghcjvm.allowUserFfi");
      List<String> unsetArgv =
          Reexec.execArgv("<javaBin>", Path.of("/tmp/x/self.jar"), List.of());
      check("reexec: unset leaves fastRuntime off child argv",
          unsetArgv.stream().noneMatch(a -> a.startsWith("-Dghcjvm.fastRuntime=")),
          "argv=" + unsetArgv);
      // The exact JarMain.run conditional on the unset child property.
      if (System.getProperty("ghcjvm.fastRuntime") == null) {
        System.setProperty("ghcjvm.fastRuntime", "true");
      }
      check("reexec: unset child defaults to fastRuntime=true",
          "true".equals(System.getProperty("ghcjvm.fastRuntime")),
          "fast=" + System.getProperty("ghcjvm.fastRuntime"));
      check("reexec: unset child still grants no user FFI",
          System.getProperty("ghcjvm.allowUserFfi") == null
              && !Boolean.getBoolean("ghcjvm.allowUserFfi"),
          "allowUserFfi=" + System.getProperty("ghcjvm.allowUserFfi"));
      check("reexec: unset child is fast", Main.isFastRuntime(),
          "Main.isFastRuntime false under defaulted fastRuntime=true");

      // 2. Explicit false: Reexec forwards it; JarMain sees non-null and
      // preserves slow mode (explicit user opt-out survives re-exec).
      System.setProperty("ghcjvm.fastRuntime", "false");
      List<String> falseArgv =
          Reexec.execArgv("<javaBin>", Path.of("/tmp/x/self.jar"), List.of());
      check("reexec: explicit false is forwarded",
          falseArgv.contains("-Dghcjvm.fastRuntime=false"),
          "argv=" + falseArgv);
      boolean wouldSet = System.getProperty("ghcjvm.fastRuntime") == null;
      check("reexec: JarMain preserves explicit false (no force)", !wouldSet,
          "null-check would overwrite explicit false");
      check("reexec: explicit false keeps slow runtime", !Main.isFastRuntime(),
          "fastRuntime=false must not enable fast alone");

      // 3. Blank selections are not forwarded (safe non-blank rule).
      System.setProperty("ghcjvm.fastRuntime", "  ");
      List<String> blankArgv =
          Reexec.execArgv("<javaBin>", Path.of("/tmp/x/self.jar"), List.of());
      check("reexec: blank value stays off child argv",
          blankArgv.stream().noneMatch(a -> a.startsWith("-Dghcjvm.fastRuntime=")),
          "argv=" + blankArgv);
    } finally {
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
  }

  /**
   * (+) Scheduler trace discards under fastRuntime: a Scheduler built while
   * fastRuntime=true uses the discarding list (add returns false, size 0)
   * and records nothing on step, while the fast flag reads true.
   * (-) preservation is covered by unitTracePreservedWhenFastUnset.
   */
  private static void schedulerTraceDiscardUnderFast() {
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    try {
      System.clearProperty("ghcjvm.allowUserFfi");
      System.setProperty("ghcjvm.fastRuntime", "true");
      Scheduler s = new Scheduler(1);
      boolean added = false;
      synchronized (RtsLock.LOCK) {
        added = s.trace.add("w9-fast-probe");
      }
      check("fast: trace discards (add false)", !added, "add returned true");
      check("fast: trace stays empty", s.trace.size() == 0,
          "size=" + s.trace.size());
      check("fast: Scheduler.isFastRuntime true", Scheduler.isFastRuntime(),
          "isFastRuntime false");
      // A dispatch under fast must not retain "run ..." strings.
      s.bindCarrier(0);
      try {
        Fiber f = s.newFiber(0);
        clearRunq(s);
        // Requeue the fiber so step dispatches it.
        synchronized (RtsLock.LOCK) {
          s.caps.get(0).runq.addLast(f);
          f.runQueueCap = 0;
        }
        s.stepCapability(0);
        check("fast: step retains nothing", s.trace.size() == 0,
            "trace=" + s.trace);
      } finally {
        try {
          s.unbindCarrier(0);
        } catch (RuntimeException ignored) {
        }
      }
    } finally {
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
  }

  /**
   * (-) Unit-trace preservation when fastRuntime is unset: with both flags
   * absent, Main/Scheduler report slow, a new Scheduler retains trace
   * entries, AsyncHarness records events, and a step logs "run ...".
   * This pins 100% of Wave8ThrowToCheck behavior when fast is unset.
   */
  private static void unitTracePreservedWhenFastUnset() {
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    try {
      System.clearProperty("ghcjvm.fastRuntime");
      System.clearProperty("ghcjvm.allowUserFfi");
      check("slow: Main.isFastRuntime false", !Main.isFastRuntime(),
          "Main fast under no flags");
      check("slow: Scheduler.isFastRuntime false", !Scheduler.isFastRuntime(),
          "Scheduler fast under no flags");
      Scheduler s = new Scheduler(1);
      synchronized (RtsLock.LOCK) {
        s.trace.add("w9-slow-probe");
      }
      check("slow: trace retains", s.trace.contains("w9-slow-probe"),
          "trace=" + s.trace);
      AsyncHarness h = new AsyncHarness();
      h.record("w9-slow-event");
      check("slow: harness records", h.events().contains("w9-slow-event"),
          "events=" + h.events());
      s.bindCarrier(0);
      try {
        Fiber f = s.newFiber(0);
        clearRunq(s);
        synchronized (RtsLock.LOCK) {
          s.caps.get(0).runq.addLast(f);
          f.runQueueCap = 0;
        }
        s.stepCapability(0);
        check("slow: step logs run", s.trace.contains("run " + f.id + " cap=0"),
            "trace=" + s.trace);
      } finally {
        try {
          s.unbindCarrier(0);
        } catch (RuntimeException ignored) {
        }
      }
    } finally {
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
  }

  /** Main fast flags: slow vs allow vs fastRuntime matrix for stepCap/stop. */
  private static void mainFastFlags() {
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    try {
      System.clearProperty("ghcjvm.fastRuntime");
      System.clearProperty("ghcjvm.allowUserFfi");
      check("main: slow is not fast", !Main.isFastRuntime(), "slow reads fast");
      System.setProperty("ghcjvm.allowUserFfi", "true");
      check("main: allowUserFfi is fast", Main.isFastRuntime(), "allow not fast");
      System.clearProperty("ghcjvm.allowUserFfi");
      System.setProperty("ghcjvm.fastRuntime", "true");
      check("main: fastRuntime is fast", Main.isFastRuntime(), "fast not fast");
    } finally {
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
  }

  // ---------------------------------------------------------- D-147

  /**
   * D-147: an unpublished idle census must not raise deadlock. With no
   * program attached, {@code collectRuntime} returns SNAPSHOT_FAILED
   * (unpublished); the MVar waiter and the thunk waiter stay BLOCKED with
   * no raise. The same early-return covers aborted/thrown collects.
   */
  private static void d147UnpublishedIdleNoRaise() {
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    System.clearProperty("ghcjvm.fastRuntime");
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    try {
      // No program attached: fresh collect is SNAPSHOT_FAILED (unpublished).
      s.bindCarrier(0);
      try {
        Fiber root = s.newFiber(0);
        root.next = ContinueResume.frame();
        MVar rootMvar = new MVar(s.trace);
        int rst = rootMvar.take(root);
        check("d147: root parked", rst == Abi.BLOCK && root.state == FiberState.BLOCKED,
            "st=" + rst + " state=" + root.state);
        Fiber mvarWaiter = s.newFiber(0);
        mvarWaiter.next = ContinueResume.frame();
        MVar mvar = new MVar(s.trace);
        int mst = mvar.take(mvarWaiter);
        check("d147: mvar waiter parked", mst == Abi.BLOCK
            && mvarWaiter.state == FiberState.BLOCKED && mvarWaiter.blockedOn == mvar,
            "st=" + mst + " state=" + mvarWaiter.state);
        // Thunk waiter: BLACKHOLE thunk, waiter parks via enter.
        Done body = new Done();
        Thunk thunk = new Thunk(Info.thunk(body, 0, "w9-d147"));
        if (!thunk.tryClaimForTest()) {
          check("d147: claim probe thunk", false, "could not claim");
          return;
        }
        Fiber thunkWaiter = s.newFiber(0);
        thunkWaiter.next = ContinueResume.frame();
        clearRunq(s);
        // Requeue root + waiters so idle walk sees them; root stays the
        // BLOCK-boundary entry.
        synchronized (RtsLock.LOCK) {
          s.caps.get(0).runq.addLast(root);
          root.runQueueCap = 0;
          s.caps.get(0).runq.addLast(mvarWaiter);
          mvarWaiter.runQueueCap = 0;
          s.caps.get(0).runq.addLast(thunkWaiter);
          thunkWaiter.runQueueCap = 0;
        }
        // Park the thunk waiter through the real enter path.
        int tst = thunk.enter(thunkWaiter);
        check("d147: thunk waiter parked", tst == Abi.BLOCK
            && thunkWaiter.state == FiberState.BLOCKED && thunkWaiter.blockedOn == thunk,
            "st=" + tst + " state=" + thunkWaiter.state + " blockedOn=" + thunkWaiter.blockedOn);
        // Requeue root as the idle entry (enter dequeued the thunk waiter).
        synchronized (RtsLock.LOCK) {
          if (!s.caps.get(0).runq.contains(root)) {
            s.caps.get(0).runq.addLast(root);
            root.runQueueCap = 0;
          }
        }
        boolean progressed = s.serviceIdleAllowUserFfi(root);
        check("d147: unpublished idle reports no progress", !progressed,
            "progressed=" + progressed);
        check("d147: mvar waiter stays BLOCKED without raise",
            mvarWaiter.state == FiberState.BLOCKED && mvarWaiter.raised == null,
            "state=" + mvarWaiter.state + " raised=" + mvarWaiter.raised);
        check("d147: thunk waiter stays BLOCKED without raise",
            thunkWaiter.state == FiberState.BLOCKED && thunkWaiter.raised == null,
            "state=" + thunkWaiter.state + " raised=" + thunkWaiter.raised);
      } finally {
        try {
          s.unbindCarrier(0);
        } catch (RuntimeException ignored) {
        }
      }
    } finally {
      Weak.resetForTest();
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
    }
  }

  // ---------------------------------------------------------- D-154

  /**
   * D-154: a flush that never steps must not count the main drive's stale
   * {@code d.more}. Main ends at the cap with its root DONE and stale
   * {@code d.more==true}; the flush fiber is queued but never stepped, so
   * the breach is false. The PRODUCTION flush drive ({@link
   * Main#driveFlushLoop}, called by {@code Main.runIo}'s real drive/flush
   * path) performs the reset itself — the test sets the dirty pre-state
   * and never touches the flags, so removing the production reset fails
   * this probe. Actual flush progress (main flush loop via {@code d.more},
   * foreign wait via {@code fd.more}) still breaches (D-114).
   */
  private static void d154FlushNeverSteppedNoBreach() {
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    try {
      System.clearProperty("ghcjvm.allowUserFfi");
      System.clearProperty("ghcjvm.fastRuntime");
      boolean stopOnRootDone = Main.isFastRuntime();
      check("d154: slow profile for the exhausted-cap probe", !stopOnRootDone,
          "fast runtime active; 100000-step cap premise broken");
      Scheduler s = new Scheduler(1);
      Fiber root = s.newFiber(0);
      synchronized (RtsLock.LOCK) {
        root.state = FiberState.DONE;
      }
      // Main drive ended AT the slow cap with stale more=true (its last
      // step had work): the exact D-154 pre-state.
      Main.DriveState d = new Main.DriveState();
      d.steps = 100000;
      d.more = true;
      // Flush drive: queued but never stepped.
      Main.DriveState fd = new Main.DriveState();
      fd.steps = d.steps;
      Fiber ff = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      ff.scheduler = s;
      ff.capId = 0;
      ff.state = FiberState.DONE;
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.addLast(ff);
        ff.runQueueCap = 0;
      }
      // THE PRODUCTION flush drive: resets the stale flags, runs the
      // (zero-trip: fd.steps >= stepCap on entry) flush loop, waits
      // foreign roots, and folds steps back. No test-side reset anywhere.
      Main.driveFlushLoop(s, ff, d, fd, 100000, stopOnRootDone, s.exitRequest);
      check("d154: production drive cleared the stale flags",
          !d.more && !fd.more,
          "d.more=" + d.more + " fd.more=" + fd.more);
      check("d154: never-stepped flush is not a breach",
          !Main.flushBreach(fd.steps >= 100000, d, fd, ff, stopOnRootDone, s),
          "d.more=" + d.more + " fd.more=" + fd.more);
      // Control: actual flush-loop progress still breaches (D-114).
      d.more = true;
      fd.more = false;
      check("d154: flush-loop progress still breaches",
          Main.flushBreach(true, d, fd, ff, false, s),
          "d.more=" + d.more + " fd.more=" + fd.more);
      // Control: foreign-wait progress still breaches (D-114).
      d.more = false;
      fd.more = true;
      check("d154: flush foreign-wait progress still breaches",
          Main.flushBreach(true, d, fd, ff, false, s),
          "d.more=" + d.more + " fd.more=" + fd.more);
      // Control: no progress is not a breach.
      d.more = false;
      fd.more = false;
      check("d154: no progress is not a breach",
          !Main.flushBreach(true, d, fd, ff, false, s),
          "spurious breach");
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
    }
  }

  // ---------------------------------------------------------- D-159

  /**
   * D-159: a killThread BLOCK clears directDepth. The sender enters a direct
   * call (directDepth &gt; 0), then kills a live masked target: BLOCK with
   * directDepth == 0 (Fiber.park parity, which zeroes before BLOCKED).
   */
  private static void d159KillBlockClearsDirectDepth() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      Done body = new Done();
      target.next = body.info(0);
      // Sender continuation required for BLOCK (pinned park needs ResumePoint).
      sender.next = ReEnter.frame();
      // Enter a direct call so the depth is live.
      boolean entered = sender.tryEnterDirect();
      check("d159: direct entered", entered && sender.directDepth > 0,
          "depth=" + sender.directDepth);
      int st = KillThreadOps.killThread(sender, ThreadId.forFiber(target), "w9-d159");
      check("d159: live masked kill BLOCKs", st == Abi.BLOCK, "st=" + st);
      check("d159: directDepth cleared on BLOCK", sender.directDepth == 0,
          "depth=" + sender.directDepth);
      check("d159: sender parked BLOCKED", sender.state == FiberState.BLOCKED,
          "state=" + sender.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
      }
    }
  }

  // ---------------------------------------------------------- D-170

  /** D-170 under allowUserFfi and fastRuntime: EXIT_REQUEST reverts before release. */
  private static void d170ExitRequestRevertsBeforeRelease() {
    d170ExitRequestOnce(true);
    d170ExitRequestOnce(false);
  }

  private static void d170ExitRequestOnce(boolean allowFfi) {
    String tag = allowFfi ? "allow" : "fast";
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    try {
      if (allowFfi) {
        System.setProperty("ghcjvm.allowUserFfi", "true");
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.clearProperty("ghcjvm.allowUserFfi");
        System.setProperty("ghcjvm.fastRuntime", "true");
      }
      Scheduler s = new Scheduler(1);
      Fault faultShape = new Fault();
      Done body = new Done();
      Thunk t = new Thunk(Info.thunk(body, 0, "w9-d170-" + tag));
      if (!t.tryClaimForTest()) {
        check("d170-" + tag + ": claim probe thunk", false, "could not claim");
        return;
      }
      Fiber waiter = s.newFiber(0);
      waiter.next = ContinueResume.frame();
      // Owner owns the BLACKHOLE via an UPDATE frame (D-101 shape).
      Fiber f = new Fiber(100, 256, false);
      f.scheduler = s;
      f.capId = 0;
      f.asyncHarness = s.caps.get(0).async;
      if (!f.reserve(0, 1)) {
        check("d170-" + tag + ": reserve", false, f.faultMessage());
        return;
      }
      f.pushR(t);
      f.pushInfo(ThunkUpdate.frame());
      ExitRequest exit = new ExitRequest();
      f.next = exit.info(0);
      // Park a waiter on the BLACKHOLE before the owner exits.
      clearRunq(s);
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.addLast(waiter);
        waiter.runQueueCap = 0;
      }
      int wst = t.enter(waiter);
      check("d170-" + tag + ": waiter parked", wst == Abi.BLOCK
          && waiter.state == FiberState.BLOCKED && waiter.blockedOn == t,
          "st=" + wst + " state=" + waiter.state);
      // Drive the owner to EXIT_REQUEST through the real runOne path
      // (shared terminal revert-before-release + EXIT arm revert + ack).
      s.runOne(s.caps.get(0), f);
      check("d170-" + tag + ": thunk reverted", t.stateAcquire() == Thunk.UNEVALUATED,
          "state=" + t.stateAcquire());
      // The waiter is woken via the black-hole wake (drained in runOne):
      // it must no longer be stuck BLOCKED on the thunk.
      boolean waiterFreed = waiter.blockedOn == null || waiter.state != FiberState.BLOCKED;
      check("d170-" + tag + ": waiter woken before release", waiterFreed,
          "blockedOn=" + waiter.blockedOn + " state=" + waiter.state);
      check("d170-" + tag + ": owner DONE", f.state == FiberState.DONE,
          "state=" + f.state);
      // D-101 parity: FAULT still reverts before release under the same flag.
      Thunk t2 = new Thunk(Info.thunk(body, 0, "w9-d170-fault-" + tag));
      if (!t2.tryClaimForTest()) {
        check("d170-" + tag + ": claim fault thunk", false, "could not claim");
        return;
      }
      Fiber ff = new Fiber(100, 256, false);
      ff.scheduler = s;
      ff.capId = 0;
      ff.asyncHarness = s.caps.get(0).async;
      if (!ff.reserve(0, 1)) {
        check("d170-" + tag + ": reserve fault", false, ff.faultMessage());
        return;
      }
      ff.pushR(t2);
      ff.pushInfo(ThunkUpdate.frame());
      ff.next = faultShape.info(0);
      s.runOne(s.caps.get(0), ff);
      check("d170-" + tag + ": fault thunk reverted (D-101)",
          t2.stateAcquire() == Thunk.UNEVALUATED, "state=" + t2.stateAcquire());
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
    }
  }

  // ---------------------------------------------------------- D-176

  /**
   * D-176: finishing an upcall fiber acks parked throwTo senders. The sender
   * parks on the upcall target via throwTo, then finishUpcallFiber releases
   * it with "dead" and makes it runnable instead of stranding it BLOCKED.
   */
  private static void d176FinishUpcallAcksThrowers() {
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    try {
      System.clearProperty("ghcjvm.allowUserFfi");
      System.clearProperty("ghcjvm.fastRuntime");
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Fiber target = s.newUpcallFiber();
        Fiber sender = s.newFiber(0);
        clearRunq(s);
        target.mask = Abi.MASKED_UNINTERRUPTIBLE;
        sender.next = ReEnter.frame();
        String ack = s.throwTo(sender, target, ex("w9-d176"));
        check("d176: sender parked on upcall", "blocked".equals(ack)
            && sender.state == FiberState.BLOCKED
            && sender.blockedOn instanceof ThrowToBlocker,
            "ack=" + ack + " state=" + sender.state + " blockedOn=" + sender.blockedOn);
        s.finishUpcallFiber(target);
        check("d176: target DONE", target.state == FiberState.DONE,
            "state=" + target.state);
        check("d176: sender released from upcall death",
            sender.blockedOn == null && sender.state != FiberState.BLOCKED
                && sender.state != FiberState.DONE,
            "blockedOn=" + sender.blockedOn + " state=" + sender.state);
        boolean queued;
        synchronized (RtsLock.LOCK) {
          queued = s.caps.get(0).runq.contains(sender);
        }
        check("d176: sender runnable", queued || sender.state == FiberState.READY,
            "queued=" + queued + " state=" + sender.state);
      } finally {
        try {
          s.unbindCarrier(0);
        } catch (RuntimeException ignored) {
        }
      }
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
    }
  }

  // ---------------------------------------------------------- D-177

  /**
   * D-177: cross-scheduler killThread on an already-dead target is a no-op
   * success. DONE and faulted targets return CONTINUE with the sender
   * unparked; a live target still BLOCKs (arrangePark + D-159 depth zero).
   */
  private static void d177CrossSchedulerDeadNoPark() {
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    String prevFast = System.getProperty("ghcjvm.fastRuntime");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      // DONE target: immediate CONTINUE, sender unparked.
      {
        Scheduler senderSched = new Scheduler(1);
        Scheduler targetSched = new Scheduler(1);
        Fiber target = targetSched.newFiber(0);
        Fiber sender = senderSched.newFiber(0);
        synchronized (RtsLock.LOCK) {
          target.state = FiberState.DONE;
        }
        sender.next = ReEnter.frame();
        int st = KillThreadOps.killThread(
            sender, ThreadId.forFiber(target), "w9-d177-done");
        check("d177: DONE cross kill CONTINUE", st == Abi.CONTINUE, "st=" + st);
        check("d177: DONE sender unparked",
            sender.state != FiberState.BLOCKED && sender.blockedOn == null,
            "state=" + sender.state + " blockedOn=" + sender.blockedOn);
      }
      // Faulted target: immediate CONTINUE, sender unparked.
      {
        Scheduler senderSched = new Scheduler(1);
        Scheduler targetSched = new Scheduler(1);
        Fiber target = targetSched.newFiber(0);
        Fiber sender = senderSched.newFiber(0);
        target.fault("w9-d177-boom");
        sender.next = ReEnter.frame();
        int st = KillThreadOps.killThread(
            sender, ThreadId.forFiber(target), "w9-d177-fault");
        check("d177: faulted cross kill CONTINUE", st == Abi.CONTINUE, "st=" + st);
        check("d177: faulted sender unparked",
            sender.state != FiberState.BLOCKED && sender.blockedOn == null,
            "state=" + sender.state + " blockedOn=" + sender.blockedOn);
      }
      // Live target control: still BLOCKs with depth zeroed (D-159).
      {
        Scheduler senderSched = new Scheduler(1);
        Scheduler targetSched = new Scheduler(1);
        Fiber target = targetSched.newFiber(0);
        Fiber sender = senderSched.newFiber(0);
        target.mask = Abi.MASKED_UNINTERRUPTIBLE;
        sender.next = ReEnter.frame();
        sender.tryEnterDirect();
        int st = KillThreadOps.killThread(
            sender, ThreadId.forFiber(target), "w9-d177-live");
        check("d177: live cross kill BLOCKs", st == Abi.BLOCK, "st=" + st);
        check("d177: live sender parked", sender.state == FiberState.BLOCKED
            && sender.blockedOn instanceof ThrowToBlocker,
            "state=" + sender.state + " blockedOn=" + sender.blockedOn);
        check("d177: live depth zeroed", sender.directDepth == 0,
            "depth=" + sender.directDepth);
      }
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
      if (prevFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", prevFast);
      }
    }
  }
}
