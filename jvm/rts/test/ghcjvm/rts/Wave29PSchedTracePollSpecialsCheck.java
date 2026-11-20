// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.ManagementFactory;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 29P: scheduler trace guards, single-capability step prologue, atomic
 * inbox poll bit, and compact special-push path.
 *
 * <p>Mode-aware, 100% pure in-process Java in both modes: every assertion
 * reads fiber state, shared counters, edge states, or a dedicated live list —
 * never {@link Scheduler#trace} for content in fast mode (it discards).
 * Default mode asserts exact trace strings; fast mode
 * ({@code -Dghcjvm.fastRuntime=true -Dghcjvm.allowUserFfi=true}) asserts the
 * trace stays empty and measures allocation silence with
 * {@link Thread#getCurrentThreadAllocatedBytes}-equivalent accounting via
 * {@link ManagementFactory#getThreadMXBean}. Both runs must print identical
 * check counts with zero failures.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29PSchedTracePollSpecialsCheck}.
 */
public final class Wave29PSchedTracePollSpecialsCheck {
  private Wave29PSchedTracePollSpecialsCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static Field fiberField(String name) throws Exception {
    Field f = Fiber.class.getDeclaredField(name);
    f.setAccessible(true);
    return f;
  }

  private static int lowestCatchRsp(Fiber f) throws Exception {
    return fiberField("lowestCatchRsp").getInt(f);
  }

  private static void dequeue(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(f.capId).runq.remove(f);
      f.runQueueCap = -1;
    }
  }

  // ---------------------------------------------------------- Part 1: trace

  private static void traceModeProbe() {
    Scheduler s = new Scheduler(1);
    try {
      check("w29p-trace-mode-flag",
          s.recordsTrace() == !FAST_MODE, "recordsTrace=" + s.recordsTrace());
      check("w29p-trace-initially-empty", s.trace.isEmpty(), "trace=" + s.trace);
    } finally {
      s.shutdown();
    }
  }

  private static void traceExactDefault() {
    if (FAST_MODE) {
      return;
    }
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      int id = f.id;
      List<String> want = new ArrayList<>();
      want.add("spawn " + id + " cap=0");
      dequeue(s, f);
      check("w29p-trace-spawn", s.trace.equals(want), "trace=" + s.trace);
      check("w29p-trace-ready", s.ready(f) && s.trace.equals(
          List.of("spawn " + id + " cap=0", "ready " + id)), "trace=" + s.trace);
      want.add("ready " + id);
      s.block(f);
      want.add("block " + id);
      check("w29p-trace-block", s.trace.equals(want), "trace=" + s.trace);
      Object token = new Object();
      s.postToOwner(f, new MessageWakeup(f, token));
      want.add("post MessageWakeup " + id);
      check("w29p-trace-post", s.trace.equals(want), "trace=" + s.trace);
      s.caps.get(0).drainInbox();
      want.add("wakeup-noop " + id + " state=RUNNING");
      check("w29p-trace-wakeup", s.trace.equals(want), "trace=" + s.trace);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    Scheduler t = new Scheduler(1);
    try {
      Fiber target = t.newFiber(0);
      Fiber sender = MVarCheck.newUnqueued(t, 0);
      HsException ex = new HsException(HsException.USER, "w29p-boom");
      t.postToOwner(target, new MessageThrowTo(target, sender, ex, true));
      t.caps.get(0).drainInbox();
      String wantMsg = "throwto-msg " + sender.id + " \u2192 " + target.id;
      check("w29p-trace-throwto-msg", t.trace.contains(wantMsg), "trace=" + t.trace);
    } finally {
      t.shutdown();
    }
  }

  private static void traceSilentFast() throws Exception {
    if (!FAST_MODE) {
      return;
    }
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      dequeue(s, f);
      s.ready(f);
      s.block(f);
      Object token = new Object();
      s.postToOwner(f, new MessageWakeup(f, token));
      s.caps.get(0).drainInbox();
      Fiber target = s.newFiber(0);
      Fiber sender = MVarCheck.newUnqueued(s, 0);
      s.postToOwner(target,
          new MessageThrowTo(target, sender, new HsException(HsException.USER, "w29p-x"), true));
      s.caps.get(0).drainInbox();
      check("w29p-trace-fast-empty", s.trace.isEmpty(), "trace=" + s.trace);
      // 50k wake/post/throwTo-adjacent cycles allocate no trace strings: the
      // refuse paths below format nothing and take no trace lock section.
      Fiber done = MVarCheck.newUnqueued(s, 0);
      done.state = FiberState.DONE;
      dequeue(s, done);
      com.sun.management.ThreadMXBean mx =
          (com.sun.management.ThreadMXBean) ManagementFactory.getThreadMXBean();
      if (!mx.isThreadAllocatedMemorySupported()) {
        check("w29p-trace-fast-alloc-skip", true, "allocation accounting unsupported");
        return;
      }
      mx.setThreadAllocatedMemoryEnabled(true);
      for (int i = 0; i < 5_000; i++) {
        s.ready(done);
        s.block(done);
      }
      long before = mx.getCurrentThreadAllocatedBytes();
      for (int i = 0; i < 50_000; i++) {
        s.ready(done);
        s.block(done);
      }
      long delta = mx.getCurrentThreadAllocatedBytes() - before;
      check("w29p-trace-fast-empty-after-50k", s.trace.isEmpty(), "trace=" + s.trace);
      // 50k formatted refuse strings would cost megabytes; anything under
      // 64 KiB proves no per-iteration trace allocation (prints the delta).
      check("w29p-trace-fast-zero-alloc", delta <= 65_536L, "delta=" + delta + "B");
      System.out.println("w29p-trace-fast-alloc-delta-bytes " + delta);
    } finally {
      s.shutdown();
    }
  }

  // ------------------------------------------------- Part 2: single-cap fast

  private static final class DoneBody extends Code {
    Info self;

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void armDone(Fiber f) {
    DoneBody body = new DoneBody();
    body.self = Info.block(body, 0, Abi.FUNCTION, "w29p-done", 0, 0, 0, 0);
    f.next = body.self;
  }


  private static void unbindQuietly(Scheduler s) {
    for (int cap = 0; cap < s.caps.size(); cap++) {
      try {
        s.unbindCarrier(cap);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  private static void singleCapPrologue() {
    Scheduler s = new Scheduler(1);
    try {
      Capability c = s.caps.get(0);
      // First step takes the full path (no owner yet) and binds the carrier.
      Fiber f = s.newFiber(0);
      armDone(f);
      int id = f.id;
      check("w29p-cap-first-step", s.stepCapability(0), "empty step refused a queued fiber");
      check("w29p-cap-first-done",
          f.state == FiberState.DONE && f.faultMessage() == null,
          "state=" + f.state + " fault=" + f.faultMessage());
      check("w29p-cap-carrier-held",
          c.carrier == Thread.currentThread(), "carrier=" + c.carrier);
      // Second step takes the Wave 29P lock-free prologue (carrier held, no
      // live dispatch): identical observable outcome, binding retained.
      Fiber g = s.newFiber(0);
      armDone(g);
      check("w29p-cap-prologue-step", s.stepCapability(0), "prologue step refused");
      check("w29p-cap-prologue-done",
          g.state == FiberState.DONE && g.faultMessage() == null,
          "state=" + g.state + " fault=" + g.faultMessage());
      check("w29p-cap-prologue-carrier-held",
          c.carrier == Thread.currentThread(), "carrier=" + c.carrier);
      if (!FAST_MODE) {
        check("w29p-cap-prologue-run-trace",
            s.trace.contains("run " + id + " cap=0")
                && s.trace.contains("run " + g.id + " cap=0"),
            "trace=" + s.trace);
      } else {
        check("w29p-cap-prologue-fast-silent", s.trace.isEmpty(), "trace=" + s.trace);
      }
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void recursiveCarrierRefusal() {
    Scheduler s = new Scheduler(1);
    try {
      Capability c = s.caps.get(0);
      s.bindCarrier(0);
      Fiber f = MVarCheck.newUnqueued(s, 0);
      c.dispatchingFiber = f;
      try {
        List<String> before = new ArrayList<>(s.trace);
        check("w29p-cap-recursive-refused", !s.stepCapability(0), "nested step ran");
        check("w29p-cap-queues-untouched",
            !c.runq.contains(f) && c.carrier == Thread.currentThread(),
            "runq=" + c.runq.size() + " carrier=" + c.carrier);
        if (!FAST_MODE) {
          List<String> want = new ArrayList<>(before);
          want.add("recursive-carrier-refuse stepCapability cap=0");
          check("w29p-cap-recursive-trace", s.trace.equals(want), "trace=" + s.trace);
        } else {
          check("w29p-cap-recursive-fast-silent",
              s.trace.equals(before), "trace=" + s.trace);
        }
      } finally {
        c.dispatchingFiber = null;
      }
      // Second live carrier on the same capability is still a hard fault.
      AtomicReference<Throwable> err = new AtomicReference<>();
      Thread other = new Thread(() -> {
        try {
          s.bindCarrier(0);
        } catch (Throwable t) {
          err.set(t);
        }
      });
      other.start();
      try {
        other.join(60_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
      }
      check("w29p-cap-o2t-d1",
          err.get() instanceof IllegalStateException, "err=" + err.get());
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void multiCapParity() {
    Scheduler s = new Scheduler(2);
    try {
      Fiber f = s.newFiber(1);
      armDone(f);
      check("w29p-cap-multi-step", s.stepCapability(1), "multi-cap step refused");
      check("w29p-cap-multi-done",
          f.state == FiberState.DONE && f.faultMessage() == null,
          "state=" + f.state + " fault=" + f.faultMessage());
      check("w29p-cap-multi-carrier",
          s.caps.get(1).carrier == Thread.currentThread(),
          "carrier=" + s.caps.get(1).carrier);
      check("w29p-cap-multi-idle", !s.stepCapability(1), "idle multi-cap step ran");
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // ---------------------------------------------------- Part 3: poll bits

  private static Fiber standaloneFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static void markInboxPreserves() {
    // Wave 29P v2: markInboxPending recomputes the summary word from fiber
    // state with zero RMWs, so arm the non-inbox legs through real state
    // (not by poking the word directly) and start from a stale word.
    Fiber f = standaloneFiber();
    f.deliveringAsync = true;
    f.allocLimitEnabled = true;
    f.deferredAsync =
        new AsyncReq(2L, new HsException(HsException.USER, "w29p-p"), "w29p");
    int keep = Fiber.POLL_DELIVERING_BIT | Fiber.POLL_LIMIT_BIT | Fiber.POLL_QUEUED_BIT;
    f.pollFlags = 0;
    f.markInboxPending();
    check("w29p-poll-sets-inbox",
        (f.pollFlags & Fiber.POLL_INBOX_BIT) != 0, "pollFlags=" + f.pollFlags);
    check("w29p-poll-preserves-bits",
        (f.pollFlags & keep) == keep, "pollFlags=" + f.pollFlags);
    int settled = f.pollFlags;
    f.markInboxPending();
    check("w29p-poll-idempotent",
        f.pollFlags == settled, "pollFlags=" + f.pollFlags);
    // No legs armed: first post publishes exactly the inbox bit, and the
    // steady-state burst path is a read-only no-op.
    Fiber g = standaloneFiber();
    g.markInboxPending();
    check("w29p-poll-zero-to-inbox",
        g.pollFlags == Fiber.POLL_INBOX_BIT, "pollFlags=" + g.pollFlags);
    g.markInboxPending();
    check("w29p-poll-burst-noop",
        g.pollFlags == Fiber.POLL_INBOX_BIT, "pollFlags=" + g.pollFlags);
  }

  private static void raisedSetsBit() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      Capability c = s.caps.get(0);
      // Simulate the mount back-pointer without a live dispatch.
      c.mountedFiber = f;
      try {
        f.deliveringAsync = true;
        f.allocLimitEnabled = true;
        f.deferredAsync =
            new AsyncReq(1L, new HsException(HsException.USER, "w29p-q"), "w29p");
        int baseline = f.refreshPollFlags();
        int wantKeep = Fiber.POLL_DELIVERING_BIT | Fiber.POLL_LIMIT_BIT | Fiber.POLL_QUEUED_BIT;
        check("w29p-raised-baseline", (baseline & wantKeep) == wantKeep,
            "baseline=" + baseline);
        Object token = new Object();
        s.postToOwner(f, new MessageWakeup(f, token));
        check("w29p-raised-flag", c.inboxPending, "inboxPending cleared");
        check("w29p-raised-inbox-bit",
            (f.pollFlags & Fiber.POLL_INBOX_BIT) != 0, "pollFlags=" + f.pollFlags);
        check("w29p-raised-preserves",
            (f.pollFlags & wantKeep) == wantKeep, "pollFlags=" + f.pollFlags);
        c.drainInbox();
        check("w29p-raised-drained", c.inbox.isEmpty() && !c.inboxPending,
            "size=" + c.inbox.size() + " pending=" + c.inboxPending);
      } finally {
        c.mountedFiber = null;
        f.deferredAsync = null;
      }
    } finally {
      s.shutdown();
    }
  }

  private static void raisedConcurrent() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      Capability c = s.caps.get(0);
      c.mountedFiber = f;
      f.deliveringAsync = true;
      try {
        f.refreshPollFlags();
        int posters = 4;
        int perPoster = 250;
        Object token = new Object();
        CountDownLatch go = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(posters);
        for (int p = 0; p < posters; p++) {
          Thread t = new Thread(() -> {
            try {
              go.await();
              for (int i = 0; i < perPoster; i++) {
                s.postToOwner(f, new MessageWakeup(f, token));
              }
            } catch (InterruptedException e) {
              Thread.currentThread().interrupt();
            } finally {
              done.countDown();
            }
          });
          t.setDaemon(true);
          t.start();
        }
        AtomicReference<Throwable> drainErr = new AtomicReference<>();
        Thread drainer = new Thread(() -> {
          try {
            go.await();
            while (done.getCount() > 0) {
              c.drainInbox();
            }
          } catch (Throwable t) {
            drainErr.set(t);
          }
        });
        drainer.setDaemon(true);
        drainer.start();
        go.countDown();
        done.await();
        drainer.join(60_000);
        check("w29p-raised-concurrent-drainer-clean", drainErr.get() == null,
            "err=" + drainErr.get());
        c.drainInbox();
        check("w29p-raised-concurrent-empty",
            c.inbox.isEmpty() && !c.inboxPending,
            "size=" + c.inbox.size() + " pending=" + c.inboxPending);
        int keep = Fiber.POLL_INBOX_BIT | Fiber.POLL_DELIVERING_BIT;
        check("w29p-raised-concurrent-bits",
            (f.pollFlags & keep) == keep, "pollFlags=" + f.pollFlags);
      } finally {
        c.mountedFiber = null;
      }
    } finally {
      s.shutdown();
    }
  }

  // ------------------------------------------------------ Part 4: specials

  private static void specialsNestedCatches() throws Exception {
    Fiber f = standaloneFiber();
    f.pushInfo(CatchFrame.frame());
    int firstLow = lowestCatchRsp(f);
    check("w29p-special-first-low", firstLow == 1, "low=" + firstLow);
    f.pushW(11L);
    f.pushInfo(MaskFrame.frame());
    f.pushW(22L);
    f.pushInfo(CatchFrame.frame());
    check("w29p-special-nested-top", f.specialTop == 3, "top=" + f.specialTop);
    check("w29p-special-nested-kinds",
        f.specialInfo[0] == CatchFrame.frame()
            && f.specialInfo[1] == MaskFrame.frame()
            && f.specialInfo[2] == CatchFrame.frame(),
        "infos set");
    check("w29p-special-nested-low", lowestCatchRsp(f) == firstLow,
        "low=" + lowestCatchRsp(f));
    check("w29p-special-nested-rsp-order",
        f.specialRsp[0] < f.specialRsp[1] && f.specialRsp[1] < f.specialRsp[2],
        "rsp not increasing");
  }

  private static void specialsEqualDepthReplace() throws Exception {
    Fiber f = standaloneFiber();
    for (int k = 0; k < 5; k++) {
      f.pushInfo(CatchFrame.frame());
    }
    check("w29p-special-repush-top-5", f.specialTop == 5, "top=" + f.specialTop);
    // Pop the top frame, then re-push at the same depth: the stale-trim leg
    // (trimSpecialsForPush) drops the dead entry so the re-push replaces it.
    f.popR();
    f.pushInfo(CatchFrame.frame());
    check("w29p-special-repush-replaced", f.specialTop == 5, "top=" + f.specialTop);
    check("w29p-special-repush-kind",
        f.specialInfo[4] == CatchFrame.frame(), "info[4] replaced");
    f.popR();
    f.dropTopSpecialIf(CatchFrame.frame());
    check("w29p-special-drop-stale",
        f.specialTop == 4 && f.specialInfo[4] == null, "top=" + f.specialTop);
    check("w29p-special-drop-low-repair", lowestCatchRsp(f) == 1,
        "low=" + lowestCatchRsp(f));
  }

  private static void specialsWholesaleClear() throws Exception {
    Fiber f = standaloneFiber();
    f.pushInfo(CatchFrame.frame());
    f.pushInfo(CatchFrame.frame());
    check("w29p-special-clear-setup", f.specialTop == 2 && lowestCatchRsp(f) == 1,
        "top=" + f.specialTop + " low=" + lowestCatchRsp(f));
    // Pop every frame, then push a catch at/below the recorded lowest catch:
    // the wholesale leg clears the side stack instead of duplicating.
    f.popR();
    f.popR();
    f.pushInfo(CatchFrame.frame());
    check("w29p-special-clear-top", f.specialTop == 1, "top=" + f.specialTop);
    check("w29p-special-clear-low", lowestCatchRsp(f) == 1, "low=" + lowestCatchRsp(f));
    check("w29p-special-clear-kind",
        f.specialInfo[0] == CatchFrame.frame(), "info[0] replaced");
    // A non-catch frame with an empty side stack records nothing.
    Fiber g = standaloneFiber();
    g.pushInfo(MaskFrame.frame());
    check("w29p-special-noncatch-empty-noop",
        g.specialTop == 0 && lowestCatchRsp(g) == Integer.MAX_VALUE,
        "top=" + g.specialTop + " low=" + lowestCatchRsp(g));
  }

  private static void specialsGrowthAndPool() throws Exception {
    Field sw = fiberField("specialWsp");
    Field low = fiberField("lowestCatchRsp");
    Fiber f = standaloneFiber();
    for (int k = 0; k < 10; k++) {
      f.pushInfo(CatchFrame.frame());
      f.pushW(k);
      f.pushInfo(MaskFrame.frame());
    }
    check("w29p-special-grown-top", f.specialTop == 20, "top=" + f.specialTop);
    check("w29p-special-grown-32", f.specialInfo.length == 32, "len=" + f.specialInfo.length);
    check("w29p-special-grown-low", low.getInt(f) == 1, "low=" + low.getInt(f));
    boolean kindsOk = true;
    for (int i = 0; i < 20; i++) {
      Info want = (i % 2 == 0) ? CatchFrame.frame() : MaskFrame.frame();
      if (f.specialInfo[i] != want) {
        kindsOk = false;
      }
    }
    check("w29p-special-grown-kinds", kindsOk, "alternation broken");

    // Capacity edge: the 17th special grows exact-16 banks to 32.
    Fiber e = standaloneFiber();
    for (int k = 0; k < 17; k++) {
      e.pushInfo(CatchFrame.frame());
    }
    check("w29p-special-edge-grown",
        e.specialTop == 17 && e.specialInfo.length == 32,
        "top=" + e.specialTop + " len=" + e.specialInfo.length);

    // Exact-16 teardown returns the scrubbed bundle to the per-thread pool;
    // the next fiber reuses it with zero stale references (INV-HEAP-002).
    Fiber a = standaloneFiber();
    a.pushInfo(CatchFrame.frame());
    a.pushInfo(CatchFrame.frame());
    a.pushInfo(CatchFrame.frame());
    a.releaseDoneStorage();
    check("w29p-special-pool-returned", sw.get(a) == null, "banks retained");
    Fiber b = standaloneFiber();
    b.pushInfo(CatchFrame.frame());
    int[] reused = (int[]) sw.get(b);
    check("w29p-special-pool-acquired",
        reused != null && reused.length == 16, "reused=" + reused);
    boolean scrubbed = true;
    for (int i = 1; i < b.specialInfo.length; i++) {
      if (b.specialInfo[i] != null) {
        scrubbed = false;
      }
    }
    check("w29p-special-pool-scrubbed",
        scrubbed && b.specialInfo[0] == CatchFrame.frame(), "stale refs leaked");
    check("w29p-special-pool-lowest", low.getInt(b) == 1, "low=" + low.getInt(b));

    // Direct clear drops every reference (INV-HEAP-002) and resets the low.
    Method clear = Fiber.class.getDeclaredMethod("clearSpecials");
    clear.setAccessible(true);
    clear.invoke(f);
    check("w29p-special-clear-top", f.specialTop == 0, "top=" + f.specialTop);
    check("w29p-special-clear-low", low.getInt(f) == Integer.MAX_VALUE,
        "low=" + low.getInt(f));
    boolean cleared = true;
    for (Info si : f.specialInfo) {
      if (si != null) {
        cleared = false;
      }
    }
    check("w29p-special-clear-norefs", cleared, "retained refs after clear");
    f.pushInfo(CatchFrame.frame());
    check("w29p-special-clear-repush",
        f.specialTop == 1 && f.specialInfo[0] == CatchFrame.frame(), "top=" + f.specialTop);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    traceModeProbe();
    traceExactDefault();
    traceSilentFast();
    singleCapPrologue();
    recursiveCarrierRefusal();
    multiCapParity();
    markInboxPreserves();
    raisedSetsBit();
    raisedConcurrent();
    specialsNestedCatches();
    specialsEqualDepthReplace();
    specialsWholesaleClear();
    specialsGrowthAndPool();
    System.out.println("wave29p-sched-trace-poll-specials " + checks + " checks failures "
        + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}

