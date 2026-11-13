// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.util.ArrayList;
import java.util.concurrent.atomic.AtomicLong;

/**
 * W13-0: {@code SwitchPoint}-guarded whole-world speculative fast paths.
 *
 * <p>Covers the five guards in {@code TODO.md} line 34: initial {@code true}
 * state via both {@code is*()} and {@code mh*().invokeExact()}, real RTS
 * operations flipping each guard monotonically to {@code false} (with the
 * other four undisturbed), idempotent repeat calls, a multi-threaded
 * global-safepoint race (4 readers in a C2-compiled hot loop gated by an
 * {@code invokeExact} predicate while a mutator invalidates), and a guarded
 * hot-loop microbenchmark before vs after invalidation.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave13SwitchPointsCheck}. Prints one ok line per check plus a
 * summary line; any failure throws.
 */
public final class Wave13SwitchPointsCheck {
  private Wave13SwitchPointsCheck() {}

  private static int checks;

  /** Guard hot-loop sink so the microbenchmark cannot be dead-code eliminated. */
  private static volatile long sink;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave13SwitchPointsCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Throwable {
    initialTrue();
    microbench();
    noPinOrShrinkDirect();
    compactRegion();
    prompts();
    asyncThrow();
    singleCapability();
    globalSafepointRace();
    System.out.println("wave13-switchpoints " + checks);
  }

  private static void assertAll(boolean single, boolean pin, boolean compact,
      boolean prompts, boolean asyncThrow, String where) throws Throwable {
    check(where + " isSingleCapability=" + single, RtsSwitchPoints.isSingleCapability() == single);
    check(where + " isNoPinOrShrink=" + pin, RtsSwitchPoints.isNoPinOrShrink() == pin);
    check(where + " isNoCompactRegions=" + compact, RtsSwitchPoints.isNoCompactRegions() == compact);
    check(where + " isNoPrompts=" + prompts, RtsSwitchPoints.isNoPrompts() == prompts);
    check(where + " isNoAsyncThrow=" + asyncThrow, RtsSwitchPoints.isNoAsyncThrow() == asyncThrow);
    check(where + " mhSingleCapability", (boolean) RtsSwitchPoints.mhSingleCapability().invokeExact() == single);
    check(where + " mhNoPinOrShrink", (boolean) RtsSwitchPoints.mhNoPinOrShrink().invokeExact() == pin);
    check(where + " mhNoCompactRegions",
        (boolean) RtsSwitchPoints.mhNoCompactRegions().invokeExact() == compact);
    check(where + " mhNoPrompts", (boolean) RtsSwitchPoints.mhNoPrompts().invokeExact() == prompts);
    check(where + " mhNoAsyncThrow",
        (boolean) RtsSwitchPoints.mhNoAsyncThrow().invokeExact() == asyncThrow);
  }

  private static void initialTrue() throws Throwable {
    RtsSwitchPoints.resetForTests();
    assertAll(true, true, true, true, true, "initial");
  }

  private static void microbench() throws Throwable {
    RtsSwitchPoints.resetForTests();
    final int n = 10_000_000;
    final MethodHandle mh = RtsSwitchPoints.mhNoPinOrShrink();
    long sum = 0;
    long t0 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      if ((boolean) mh.invokeExact()) {
        sum += i;
      } else {
        sum -= i;
      }
    }
    long trueNs = System.nanoTime() - t0;
    sink = sum;
    long expect = ((long) n) * (n - 1) / 2;
    check("bench true-branch sum exact", sum == expect);
    System.out.println("w13-bench pin-guard true: "
        + String.format("%.3f", (double) trueNs / n) + " ns/op (sum=" + sum + ")");

    RtsSwitchPoints.invalidateNoPinOrShrink();
    check("bench guard false after invalidate",
        !(boolean) RtsSwitchPoints.mhNoPinOrShrink().invokeExact());
    sum = 0;
    t0 = System.nanoTime();
    for (int i = 0; i < n; i++) {
      if ((boolean) mh.invokeExact()) {
        sum += i;
      } else {
        sum -= i;
      }
    }
    long falseNs = System.nanoTime() - t0;
    sink = sum;
    check("bench false-branch sum exact", sum == -expect);
    System.out.println("w13-bench pin-guard false: "
        + String.format("%.3f", (double) falseNs / n) + " ns/op (sum=" + sum + ")");
  }

  private static void noPinOrShrinkDirect() throws Throwable {
    RtsSwitchPoints.resetForTests();
    assertAll(true, true, true, true, true, "pin-pre");
    RtsSwitchPoints.invalidateNoPinOrShrink();
    assertAll(true, false, true, true, true, "pin-post");
    // Idempotent: the repeat pays no second safepoint and changes nothing.
    RtsSwitchPoints.invalidateNoPinOrShrink();
    assertAll(true, false, true, true, true, "pin-repeat");
  }

  private static void compactRegion() throws Throwable {
    RtsSwitchPoints.resetForTests();
    assertAll(true, true, true, true, true, "compact-pre");
    Object region = CompactRegionOps.newRegion(0);
    check("newRegion returns a CompactRegion", region instanceof CompactRegion);
    assertAll(true, true, false, true, true, "compact-post");
    CompactRegionOps.newRegion(0);
    assertAll(true, true, false, true, true, "compact-repeat");
  }

  private static Fiber freshFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Minimal applicable prompt action (mirrors PromptCheck's Action shape). */
  private static final class PromptAction extends Code {
    final Info entry =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "w13-prompt-action", 0, 0, 1, 0, 0);

    @Override public int run(int label, Fiber f) {
      f.r[0] = null;
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static void prompts() throws Throwable {
    // CaptureFrame.push path.
    RtsSwitchPoints.resetForTests();
    assertAll(true, true, true, true, true, "prompt-cap-pre");
    Fiber c = freshFiber();
    check("CaptureFrame.push succeeds", CaptureFrame.push(c));
    assertAll(true, true, true, false, true, "prompt-cap-post");
    check("CaptureFrame.push repeat succeeds", CaptureFrame.push(c));
    assertAll(true, true, true, false, true, "prompt-cap-repeat");

    // PromptTagOps.prompt path (real PromptFrame push).
    RtsSwitchPoints.resetForTests();
    assertAll(true, true, true, true, true, "prompt-tag-pre");
    Fiber p = freshFiber();
    PromptTag tag = PromptTag.fresh();
    check("PromptTagOps.prompt installs", PromptTagOps.prompt(p, tag, new PromptAction().entry)
        == Abi.CONTINUE);
    assertAll(true, true, true, false, true, "prompt-tag-post");

    // ContinuationCapture.prepare success path (manual prompt push performs
    // no hook itself, so prepare is the isolated trigger).
    RtsSwitchPoints.resetForTests();
    assertAll(true, true, true, true, true, "capture-pre");
    Fiber q = freshFiber();
    PromptTag tag2 = PromptTag.fresh();
    check("manual prompt reserve", q.reserve(0, 2));
    q.pushR(tag2);
    q.pushInfo(PromptFrame.frame());
    ContinuationCapture.prepare(q, tag2);
    assertAll(true, true, true, false, true, "capture-post");
  }

  private static void asyncThrow() throws Throwable {
    // KillThreadOps self-kill path (Scheduler(1) must not disturb singleCap).
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    Fiber a = s.newFiber(0);
    ThreadId tid = ThreadId.forFiber(a);
    int st = KillThreadOps.killThread(a, tid, "w13-boom");
    check("self-kill raises", st == Abi.RAISE);
    assertAll(true, true, true, true, false, "async-kill-post");
    check("self-kill repeat raises", KillThreadOps.killThread(a, tid, "w13-again") == Abi.RAISE);
    assertAll(true, true, true, true, false, "async-kill-repeat");
    s.shutdown();

    // Direct Fiber.enqueueAsync path.
    RtsSwitchPoints.resetForTests();
    Scheduler s2 = new Scheduler(1);
    Fiber f = s2.newFiber(0);
    f.enqueueAsync(new AsyncReq(0L, new HsException(HsException.USER, "w13-direct"), "w13", null));
    assertAll(true, true, true, true, false, "async-enqueue-post");
    s2.shutdown();
  }

  private static void singleCapability() throws Throwable {
    // Foreign bound-thread entry path.
    RtsSwitchPoints.resetForTests();
    assertAll(true, true, true, true, true, "single-bound-pre");
    BoundThread bt = new BoundThread(new ArrayList<>());
    check("bound thread runs", bt.runBound(() -> 42) == 42);
    assertAll(false, true, true, true, true, "single-bound-post");

    // Multi-capability scheduler path (constructor + cap>=1 bind, idempotent).
    RtsSwitchPoints.resetForTests();
    assertAll(true, true, true, true, true, "single-sched-pre");
    Scheduler m = new Scheduler(2);
    assertAll(false, true, true, true, true, "single-sched-post");
    m.bindCarrier(1);
    try {
      assertAll(false, true, true, true, true, "single-bind-repeat");
    } finally {
      m.unbindCarrier(1);
    }
    m.shutdown();
  }

  private static volatile int raceVersion;
  private static volatile boolean raceDone;

  private static void globalSafepointRace() throws Throwable {
    RtsSwitchPoints.resetForTests();
    final MethodHandle mh = RtsSwitchPoints.mhNoPinOrShrink();
    check("race guard true before", (boolean) mh.invokeExact());
    final int readers = 4;
    final AtomicLong total = new AtomicLong();
    final AtomicLong slow = new AtomicLong();
    final AtomicLong stale = new AtomicLong();
    final AtomicLong failure = new AtomicLong();
    final java.util.concurrent.CountDownLatch ready = new java.util.concurrent.CountDownLatch(readers);
    final java.util.concurrent.CountDownLatch go = new java.util.concurrent.CountDownLatch(1);
    Thread[] threads = new Thread[readers];
    for (int t = 0; t < readers; t++) {
      threads[t] = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
          return;
        }
        long n = 0;
        long s = 0;
        long st = 0;
        try {
          while (!raceDone) {
            // Read shared state FIRST: any version != 0 observed here was
            // written strictly after invalidateAll returned, so the guard
            // read below must be false. A (true, !=0) pair is a stale
            // post-invalidation fast-path observation.
            int v = raceVersion;
            boolean g = (boolean) mh.invokeExact();
            n++;
            if (g) {
              if (v != 0) {
                st++;
              }
            } else {
              s++;
            }
          }
        } catch (Throwable failureCause) {
          failure.incrementAndGet();
          failureCause.printStackTrace(System.out);
        }
        total.addAndGet(n);
        slow.addAndGet(s);
        stale.addAndGet(st);
      });
      threads[t].setDaemon(true);
      threads[t].start();
    }
    ready.await();
    go.countDown();
    // Warmup: readers spin hot (C2 compiles the gated loop) before the cutover.
    Thread.sleep(150);
    try {
      RtsSwitchPoints.invalidateNoPinOrShrink();
      raceVersion = 1;
      // Cooldown: every reader must observe the post-invalidation slow path.
      Thread.sleep(150);
    } finally {
      raceDone = true;
    }
    for (Thread thread : threads) {
      thread.join(60_000);
      check("race reader exits", !thread.isAlive());
    }
    check("race no reader failure", failure.get() == 0);
    check("race >= 1M iterations (saw " + total.get() + ")", total.get() >= 1_000_000);
    check("race readers saw pre-cutover fast path", total.get() > slow.get());
    check("race readers saw post-cutover slow path", slow.get() > 0);
    check("race zero stale fast-path observations", stale.get() == 0);
    System.out.println("w13-race total=" + total.get() + " slow=" + slow.get()
        + " stale=" + stale.get());
  }
}
