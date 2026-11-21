// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 29W: lazy {@code Fiber.pending} plus single-lock zero-alloc
 * owner-immediate {@code Scheduler.throwTo}.
 *
 * <p>Mode-aware, 100% pure in-process Java in both modes. Default mode
 * asserts the exact slow-path outcomes (events, retention, {@code
 * lastRaised}); fast mode ({@code -Dghcjvm.fastRuntime=true} or {@code
 * -Dghcjvm.allowUserFfi=true}) asserts the fused outcomes (no {@code
 * MessageThrowTo}/{@code AsyncReq}/{@code ArrayDeque} allocation, no
 * {@code OwnerActivity} open/close, single lock section) with identical
 * delivery semantics.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29WLazyPendingDirectThrowToCheck}.
 */
public final class Wave29WLazyPendingDirectThrowToCheck {
  private Wave29WLazyPendingDirectThrowToCheck() {}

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

  private static HsException ex(String tag) {
    return new HsException(HsException.USER, tag);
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

  private static void clearRunq(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.clear();
    }
  }

  private static Object pendingOf(Fiber f) throws Exception {
    Field fld = Fiber.class.getDeclaredField("pending");
    fld.setAccessible(true);
    return fld.get(f);
  }

  private static void assertCapClean(String tag, Scheduler s) {
    Capability c = s.caps.get(0);
    check(tag + " depth-0", c.ownerActivityDepth == 0, "depth=" + c.ownerActivityDepth);
    check(tag + " thread-null", c.ownerActivityThread == null,
        "thread=" + c.ownerActivityThread);
    check(tag + " marker-null", c.dispatchingFiber == null, "marker=" + c.dispatchingFiber);
  }

  private static boolean mvarQueuesEmpty(MVar m) throws Exception {
    Method q = MVar.class.getDeclaredMethod("queuesEmpty");
    q.setAccessible(true);
    return (Boolean) q.invoke(m);
  }

  private static long timerNextDeadline(TimerService ts) throws Exception {
    Field f = TimerService.class.getDeclaredField("nextDeadline");
    f.setAccessible(true);
    return f.getLong(ts);
  }

  public static void main(String[] args) throws Exception {
    lazyPending();
    directUnmaskedReady();
    directMvarParked();
    directTimerParked();
    lostTimerFallback();
    maskedUninterruptible();
    deadTarget();
    nullValidation();
    zeroAllocSteadyState();
    bytecodeBudgets();
    System.out.println(
        "wave29w-lazy-pending-direct-throwto " + checks + " checks failures " + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ lazy pending

  private static void lazyPending() throws Exception {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      check("w29w-lazy-ctor-null", pendingOf(f) == null, "pending=" + pendingOf(f));
      check("w29w-lazy-ctor-empty", !f.hasPendingAsync(), "hasPendingAsync");
      check("w29w-lazy-ctor-count", f.pendingAsyncCount() == 0, "n=" + f.pendingAsyncCount());
      check("w29w-lazy-ctor-poll", f.pollAsync() == null, "poll=" + f.pollAsync());
      check("w29w-lazy-ctor-drain", f.drainPendingAsync().isEmpty(), "drain non-empty");
      check("w29w-lazy-ctor-snapshot", f.pendingAsyncSnapshot().isEmpty(), "snapshot non-empty");

      Fiber p = Fiber.newPooledScheduledFiber(s, 0, Abi.DEFAULT_FUEL, 64, false);
      check("w29w-lazy-pooled-null", pendingOf(p) == null, "pending=" + pendingOf(p));
      check("w29w-lazy-pooled-empty", !p.hasPendingAsync() && p.pendingAsyncCount() == 0,
          "has=" + p.hasPendingAsync() + " n=" + p.pendingAsyncCount());

      // Lazy allocation on first enqueue.
      AsyncReq r1 = new AsyncReq(1L, ex("w29w-1"), "w29w", null);
      f.enqueueAsync(r1);
      check("w29w-lazy-alloc", pendingOf(f) != null, "still null after enqueue");
      check("w29w-lazy-count1", f.pendingAsyncCount() == 1, "n=" + f.pendingAsyncCount());
      check("w29w-lazy-snapshot1", f.pendingAsyncSnapshot().size() == 1, "snapshot");

      // Non-empty queue survives releaseDoneStorage (it runs before
      // ackThrowers drains on the DONE path).
      f.releaseDoneStorage();
      check("w29w-lazy-keep-nonempty",
          pendingOf(f) != null && f.pendingAsyncCount() == 1,
          "pending=" + pendingOf(f) + " n=" + f.pendingAsyncCount());

      // Death drain scrubs back to null.
      List<AsyncReq> drained = f.drainPendingAsync();
      check("w29w-lazy-drain1",
          drained.size() == 1 && drained.get(0) == r1, "drained=" + drained);
      check("w29w-lazy-drain-null", pendingOf(f) == null, "pending=" + pendingOf(f));
      check("w29w-lazy-drain-empty",
          !f.hasPendingAsync() && f.pendingAsyncCount() == 0 && f.pollAsync() == null,
          "stale entries");

      // An emptied (but allocated) deque is scrubbed by releaseDoneStorage.
      AsyncReq r2 = new AsyncReq(2L, ex("w29w-2"), "w29w", null);
      f.enqueueAsync(r2);
      check("w29w-lazy-realloc", pendingOf(f) != null, "still null");
      check("w29w-lazy-poll2", f.pollAsync() == r2, "poll mismatch");
      check("w29w-lazy-emptied-live", pendingOf(f) != null && !f.hasPendingAsync(),
          "pending=" + pendingOf(f));
      f.releaseDoneStorage();
      check("w29w-lazy-scrub-empty", pendingOf(f) == null, "pending=" + pendingOf(f));
    } finally {
      s.shutdown();
    }
    // ackThrowers ordering: releaseDoneStorage (non-empty kept) then death drain.
    Scheduler s2 = new Scheduler(1);
    try {
      Fiber t = s2.newFiber(0);
      Fiber snd = s2.newFiber(0);
      AsyncReq r3 = new AsyncReq(3L, ex("w29w-3"), "w29w", snd);
      t.enqueueAsync(r3);
      t.releaseDoneStorage();
      check("w29w-lazy-ack-kept", pendingOf(t) != null && t.pendingAsyncCount() == 1,
          "pending=" + pendingOf(t));
      t.state = FiberState.DONE;
      s2.ackThrowers(t, "dead");
      check("w29w-lazy-ack-drained", pendingOf(t) == null && !t.hasPendingAsync(),
          "pending=" + pendingOf(t));
      check("w29w-lazy-ack-released", r3.state() == AsyncReq.State.RELEASED,
          "state=" + r3.state());
      check("w29w-lazy-ack-sender-free",
          snd.blockedOn == null && snd.state != FiberState.BLOCKED,
          "blockedOn=" + snd.blockedOn + " state=" + snd.state);
    } finally {
      s2.shutdown();
    }
  }

  // -------------------------------------------------- direct unmasked ready

  private static void directUnmaskedReady() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.UNMASKED;
      HsException e = ex("w29w-ready");
      String ack = s.throwTo(sender, target, e);
      check("w29w-ready-ack", "delivered".equals(ack), "ack=" + ack);
      check("w29w-ready-raised", target.raised == e, "raised=" + target.raised);
      check("w29w-ready-delivering", target.deliveringAsync, "deliveringAsync=false");
      synchronized (RtsLock.LOCK) {
        check("w29w-ready-queued", c.runq.contains(target), "runq=" + c.runq);
      }
      check("w29w-ready-sender-free",
          sender.blockedOn == null && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      if (!FAST_MODE) {
        // Slow path enqueues (then delivers) exactly as before: the deque
        // exists but is drained.
        check("w29w-ready-no-pending",
            !target.hasPendingAsync() && pendingOf(target) != null,
            "pending=" + pendingOf(target));
      } else {
        // Fused path never touches the deque: it stays unallocated.
        check("w29w-ready-no-pending",
            !target.hasPendingAsync() && pendingOf(target) == null,
            "pending=" + pendingOf(target));
      }
      check("w29w-ready-no-request", s.throwToPendingSnapshot().isEmpty(),
          "pending=" + s.throwToPendingSnapshot());
      if (!FAST_MODE) {
        check("w29w-ready-last-raised", c.async.lastRaised() != null, "lastRaised=null");
      } else {
        check("w29w-ready-fused-silent", c.async.lastRaised() == null,
            "lastRaised=" + c.async.lastRaised());
      }
      assertCapClean("w29w-ready", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // -------------------------------------------------- direct MVar-parked

  private static void directMvarParked() throws Exception {
    for (int mask : new int[] {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE}) {
      String tag = mask == Abi.UNMASKED ? "unmasked" : "mi";
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability c = s.caps.get(0);
        MVar m = new MVar();
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        clearRunq(s, 0);
        target.mask = mask;
        target.next = ContinueResume.frame();
        m.take(target);
        check("w29w-mvar-" + tag + "-parked",
            target.state == FiberState.BLOCKED && target.blockedOn == m,
            "state=" + target.state + " blockedOn=" + target.blockedOn);
        HsException e = ex("w29w-mvar-" + tag);
        String ack = s.throwTo(sender, target, e);
        check("w29w-mvar-" + tag + "-ack", "delivered".equals(ack), "ack=" + ack);
        check("w29w-mvar-" + tag + "-raised", target.raised == e, "raised=" + target.raised);
        check("w29w-mvar-" + tag + "-delivering", target.deliveringAsync,
            "deliveringAsync=false");
        check("w29w-mvar-" + tag + "-unlinked",
            target.blockedOn == null && target.waitToken == null
                && target.state == FiberState.READY,
            "blockedOn=" + target.blockedOn + " token=" + target.waitToken
                + " state=" + target.state);
        synchronized (RtsLock.LOCK) {
          check("w29w-mvar-" + tag + "-queued", c.runq.contains(target), "runq=" + c.runq);
        }
        check("w29w-mvar-" + tag + "-queues-empty", mvarQueuesEmpty(m), "waiters remain");
        check("w29w-mvar-" + tag + "-sender-free",
            sender.blockedOn == null && sender.state != FiberState.BLOCKED,
            "blockedOn=" + sender.blockedOn + " state=" + sender.state);
        if (!FAST_MODE) {
          check("w29w-mvar-" + tag + "-no-pending",
              !target.hasPendingAsync() && pendingOf(target) != null,
              "pending=" + pendingOf(target));
        } else {
          check("w29w-mvar-" + tag + "-no-pending",
              !target.hasPendingAsync() && pendingOf(target) == null,
              "pending=" + pendingOf(target));
        }
        if (!FAST_MODE) {
          check("w29w-mvar-" + tag + "-last-raised", c.async.lastRaised() != null,
              "lastRaised=null");
        } else {
          check("w29w-mvar-" + tag + "-fused-silent", c.async.lastRaised() == null,
              "lastRaised=" + c.async.lastRaised());
        }
        assertCapClean("w29w-mvar-" + tag, s);
      } finally {
        unbindQuietly(s);
        s.shutdown();
      }
    }
  }

  // -------------------------------------------------- direct timer-parked

  private static void directTimerParked() throws Exception {
    for (int mask : new int[] {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE}) {
      String tag = mask == Abi.UNMASKED ? "unmasked" : "mi";
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability c = s.caps.get(0);
        TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        clearRunq(s, 0);
        target.mask = mask;
        target.next = ContinueResume.frame();
        TimerService.Handle h = ts.arm(target, 60_000L);
        check("w29w-timer-" + tag + "-parked",
            target.state == FiberState.BLOCKED && target.blockedOn == h,
            "state=" + target.state + " blockedOn=" + target.blockedOn);
        HsException e = ex("w29w-timer-" + tag);
        String ack = s.throwTo(sender, target, e);
        check("w29w-timer-" + tag + "-ack", "delivered".equals(ack), "ack=" + ack);
        check("w29w-timer-" + tag + "-raised", target.raised == e, "raised=" + target.raised);
        check("w29w-timer-" + tag + "-delivering", target.deliveringAsync,
            "deliveringAsync=false");
        check("w29w-timer-" + tag + "-unlinked",
            target.blockedOn == null && target.waitToken == null
                && target.state == FiberState.READY,
            "blockedOn=" + target.blockedOn + " token=" + target.waitToken
                + " state=" + target.state);
        synchronized (RtsLock.LOCK) {
          check("w29w-timer-" + tag + "-queued", c.runq.contains(target), "runq=" + c.runq);
        }
        check("w29w-timer-" + tag + "-edges-empty", ts.waitEdges().isEmpty(),
            "edges=" + ts.waitEdges());
        check("w29w-timer-" + tag + "-deadline-max",
            timerNextDeadline(ts) == Long.MAX_VALUE, "nextDeadline=" + timerNextDeadline(ts));
        check("w29w-timer-" + tag + "-sender-free",
            sender.blockedOn == null && sender.state != FiberState.BLOCKED,
            "blockedOn=" + sender.blockedOn + " state=" + sender.state);
        if (!FAST_MODE) {
          check("w29w-timer-" + tag + "-no-pending",
              !target.hasPendingAsync() && pendingOf(target) != null,
              "pending=" + pendingOf(target));
        } else {
          check("w29w-timer-" + tag + "-no-pending",
              !target.hasPendingAsync() && pendingOf(target) == null,
              "pending=" + pendingOf(target));
        }
        if (!FAST_MODE) {
          check("w29w-timer-" + tag + "-last-raised", c.async.lastRaised() != null,
              "lastRaised=null");
        } else {
          check("w29w-timer-" + tag + "-fused-silent", c.async.lastRaised() == null,
              "lastRaised=" + c.async.lastRaised());
        }
        assertCapClean("w29w-timer-" + tag, s);
      } finally {
        unbindQuietly(s);
        s.shutdown();
      }
    }
  }

  // -------------------------------------------------- settled-timer LOST

  private static void lostTimerFallback() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability c = s.caps.get(0);
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.UNMASKED;
      target.next = ContinueResume.frame();
      // Already-due arm settles the edge immediately (fired but unapplied):
      // the classic LOST race. The fused path must fall back to the exact
      // slow-path handling.
      ts.arm(target, 0L);
      check("w29w-lost-parked",
          target.state == FiberState.BLOCKED && target.blockedOn instanceof TimerService.Handle,
          "state=" + target.state + " blockedOn=" + target.blockedOn);
      HsException e = ex("w29w-lost");
      String ack = s.throwTo(sender, target, e);
      check("w29w-lost-ack", "blocked".equals(ack), "ack=" + ack);
      check("w29w-lost-sender-parked",
          sender.blockedOn instanceof ThrowToBlocker && sender.state == FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check("w29w-lost-deferred", target.deferredAsync != null, "deferredAsync=null");
      check("w29w-lost-not-delivered", !target.deliveringAsync && target.raised == null,
          "delivering=" + target.deliveringAsync + " raised=" + target.raised);
      if (!FAST_MODE) {
        boolean deferLost = false;
        for (String ev : c.async.events()) {
          if (ev.startsWith("defer-lost ")) {
            deferLost = true;
          }
        }
        check("w29w-lost-defer-event", deferLost, "events=" + c.async.events());
      } else {
        check("w29w-lost-silent", c.async.events().isEmpty(), "events=" + c.async.events());
      }
      assertCapClean("w29w-lost", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // -------------------------------------------------- masked / dead / null

  private static void maskedUninterruptible() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar();
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      target.next = ContinueResume.frame();
      m.take(target);
      String ack = s.throwTo(sender, target, ex("w29w-masked"));
      check("w29w-masked-ack", "blocked".equals(ack), "ack=" + ack);
      check("w29w-masked-sender-parked",
          sender.blockedOn instanceof ThrowToBlocker && sender.state == FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check("w29w-masked-queued", target.hasPendingAsync(), "no pending request");
      check("w29w-masked-no-deliver", !target.deliveringAsync && target.raised == null,
          "delivering=" + target.deliveringAsync + " raised=" + target.raised);
      assertCapClean("w29w-masked", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void deadTarget() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.state = FiberState.DONE;
      String ack = s.throwTo(sender, target, ex("w29w-dead"));
      check("w29w-dead-ack", "dead".equals(ack), "ack=" + ack);
      check("w29w-dead-sender-free",
          sender.blockedOn == null && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      assertCapClean("w29w-dead", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  private static void nullValidation() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      try {
        s.throwTo(null, target, ex("w29w-null"));
        check("w29w-null-sender", false, "no NPE");
      } catch (NullPointerException npe) {
        check("w29w-null-sender", "sender".equals(npe.getMessage()),
            "message=" + npe.getMessage());
      }
      try {
        s.throwTo(sender, null, ex("w29w-null"));
        check("w29w-null-target", false, "no NPE");
      } catch (NullPointerException npe) {
        check("w29w-null-target", "target".equals(npe.getMessage()),
            "message=" + npe.getMessage());
      }
      try {
        s.throwTo(sender, target, null);
        check("w29w-null-ex", false, "no NPE");
      } catch (NullPointerException npe) {
        check("w29w-null-ex", "exception".equals(npe.getMessage()),
            "message=" + npe.getMessage());
      }
      assertCapClean("w29w-null", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // -------------------------------------------------- zero-alloc round-trips

  private static void zeroAllocSteadyState() throws Exception {
    if (!FAST_MODE) {
      check("w29w-alloc-default-skip", true, "slow path allocates by design");
      return;
    }
    java.lang.management.ThreadMXBean mx =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (!(mx instanceof com.sun.management.ThreadMXBean bean)
        || !bean.isThreadAllocatedMemorySupported()) {
      check("w29w-alloc-supported", false, "allocated bytes not supported");
      return;
    }
    try {
      if (!bean.isThreadAllocatedMemoryEnabled()) {
        bean.setThreadAllocatedMemoryEnabled(true);
      }
    } catch (Throwable ignored) {
      // Already enabled.
    }
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      MVar m = new MVar();
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      HsException e = ex("w29w-alloc");
      // Warmup: fused MVar + timer round-trips (also proves re-park works).
      for (int i = 0; i < 50; i++) {
        target.mask = Abi.UNMASKED;
        target.state = FiberState.RUNNING;
        target.next = ContinueResume.frame();
        m.take(target);
        if (!"delivered".equals(s.throwTo(sender, target, e))) {
          check("w29w-alloc-mvar-warmup", false, "iter=" + i);
          return;
        }
        target.raised = null;
        target.deliveringAsync = false;
        target.state = FiberState.RUNNING;
        target.next = ContinueResume.frame();
        ts.arm(target, 60_000L);
        if (!"delivered".equals(s.throwTo(sender, target, e))) {
          check("w29w-alloc-timer-warmup", false, "iter=" + i);
          return;
        }
        target.raised = null;
        target.deliveringAsync = false;
      }
      clearRunq(s, 0);
      final int iters = 300;
      // The park (WaitEdge + queue nodes) allocates outside the byte window;
      // only the throwTo call itself is measured.
      long mvarBytes = 0;
      for (int i = 0; i < iters; i++) {
        target.state = FiberState.RUNNING;
        target.next = ContinueResume.frame();
        m.take(target);
        long t0 = bean.getCurrentThreadAllocatedBytes();
        String ack = s.throwTo(sender, target, e);
        long t1 = bean.getCurrentThreadAllocatedBytes();
        mvarBytes += t1 - t0;
        if (!"delivered".equals(ack)) {
          check("w29w-alloc-mvar-ack", false, "iter=" + i + " ack=" + ack);
          return;
        }
        target.raised = null;
        target.deliveringAsync = false;
      }
      check("w29w-alloc-mvar-zero", mvarBytes == 0,
          "throwTo bytes=" + mvarBytes + " over " + iters + " iters");
      long timerBytes = 0;
      for (int i = 0; i < iters; i++) {
        target.state = FiberState.RUNNING;
        target.next = ContinueResume.frame();
        ts.arm(target, 60_000L);
        long t0 = bean.getCurrentThreadAllocatedBytes();
        String ack = s.throwTo(sender, target, e);
        long t1 = bean.getCurrentThreadAllocatedBytes();
        timerBytes += t1 - t0;
        if (!"delivered".equals(ack)) {
          check("w29w-alloc-timer-ack", false, "iter=" + i + " ack=" + ack);
          return;
        }
        target.raised = null;
        target.deliveringAsync = false;
      }
      check("w29w-alloc-timer-zero", timerBytes == 0,
          "throwTo bytes=" + timerBytes + " over " + iters + " iters");
      check("w29w-alloc-no-pending",
          !target.hasPendingAsync() && pendingOf(target) == null,
          "pending=" + pendingOf(target));
      check("w29w-alloc-no-request", s.throwToPendingSnapshot().isEmpty(),
          "pending=" + s.throwToPendingSnapshot());
      assertCapClean("w29w-alloc", s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  // -------------------------------------------------- bytecode budgets

  private static Map<String, Integer> codeSizes(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String res = cls.getSimpleName() + ".class";
    try (var raw = cls.getResourceAsStream(res)) {
      if (raw == null) {
        throw new AssertionError("no class resource " + res);
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        String name = mm.methodName().stringValue();
        int sum = 0;
        boolean present = false;
        var code = mm.code();
        if (code.isPresent()) {
          present = true;
          CodeModel cmodel = code.get();
          for (CodeElement elt : cmodel) {
            if (elt instanceof Instruction i) {
              sum += i.sizeInBytes();
            }
          }
        }
        if (present) {
          out.putIfAbsent(name, sum);
        }
      }
    }
    return out;
  }

  private static void bytecodeBudgets() throws Exception {
    Map<String, Integer> fiber = codeSizes(Fiber.class);
    Integer unwind = fiber.get("unwindRangeFast");
    Integer push = fiber.get("noteSpecialPushSlow");
    Integer raise = fiber.get("raise");
    check("w29w-bytecode-unwind-present", unwind != null, "missing");
    check("w29w-bytecode-push-present", push != null, "missing");
    check("w29w-bytecode-raise-present", raise != null, "missing");
    check("w29w-bytecode-unwind-budget",
        unwind != null && unwind <= 260, "unwindRangeFast=" + unwind);
    check("w29w-bytecode-push-budget",
        push != null && push <= 110, "noteSpecialPushSlow=" + push);
    check("w29w-bytecode-raise-budget", raise != null && raise <= 80, "raise=" + raise);
    Map<String, Integer> sched = codeSizes(Scheduler.class);
    Integer dispatch = sched.get("runFastDispatch");
    Integer batch = sched.get("runFastDispatchBatch");
    check("w29w-bytecode-dispatch-present", dispatch != null, "missing");
    check("w29w-bytecode-batch-present", batch != null, "missing");
    check("w29w-bytecode-dispatch-budget",
        dispatch != null && dispatch <= 260, "runFastDispatch=" + dispatch);
    check("w29w-bytecode-batch-budget",
        batch != null && batch <= 300, "runFastDispatchBatch=" + batch);
    System.out.println("w29w-bytecode unwindRangeFast=" + unwind
        + " noteSpecialPushSlow=" + push + " raise=" + raise
        + " runFastDispatch=" + dispatch + " runFastDispatchBatch=" + batch);
  }
}
