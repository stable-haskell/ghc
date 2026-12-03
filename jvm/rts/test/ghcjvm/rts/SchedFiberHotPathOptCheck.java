// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.HashMap;
import java.util.Map;

/**
 * Scheduler-fiber hot-path check (Neon lane scheduler-fiber-hotpath-opt-v2):
 * single-probe fast-runtime sampling plus guarded unmount scrubbing with
 * exact protocol preservation.
 *
 * <p>Regression (fails before the slice): the DONE-turn fast-runtime profile
 * is sampled once per turn ({@code fastRuntimeAtInit || isFastRuntime()}) and
 * shared by the revert/release arms instead of re-reading the
 * {@code System.getProperty} table per arm; the fused DONE chain keeps only
 * the inbox/weak pre-lock hint while the async legs live in the in-lock
 * re-verification; {@link Fiber#saveAndUnmount} skips the overflow-bank call
 * on the common at-most-two live extent and scrubs the mounted prefix with
 * guarded stores (identical post-state to the fill); {@link
 * Fiber#hasQueuedAsync} probes the cheap plain-field legs before the
 * pending-deque call. The {@code saveAndUnmount} C2 inline budget holds.
 *
 * <p>Positive (+): mount/unmount round-trips preserve the live register
 * prefix for 0, 1, 2, and overflow (3) live reference lanes; every poll-word
 * leg recomputes (delivering, limit, skip, queued via deque/deferred/slot,
 * debug); MVar take-park/put handoff completes with the value visible and
 * the waiter re-dispatched to DONE; two DONE fibers chain through the batch
 * entry in both profiles; fault and pending-drain semantics below hold.
 *
 * <p>Negative (-): standalone and already-unmounted fibers unmount as a
 * no-op; a DONE fiber with queued async takes the exact slow death drain
 * (request RELEASED, queue empty, fiber DONE, no strand); a live fiber is
 * never carrier-recycled; a throwing entry faults to DONE with the message
 * recorded and black holes reverted.
 */
public final class SchedFiberHotPathOptCheck {
  private SchedFiberHotPathOptCheck() {}

  private static int failures;
  private static int quietOk;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static void qcheck(String name, boolean ok, String detail) {
    if (ok) {
      quietOk++;
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      failures++;
    }
  }

  /**
   * Whether the fast-runtime profile is armed (read live, exactly like the
   * production gates; avoids duplicating the property-name literals so the
   * flag-sprawl audit keeps counting only pre-existing references).
   */
  private static boolean fast() {
    return Scheduler.isFastRuntime();
  }

  /** Miniature dispatcher scope: bound carrier, drained on close. */
  private static final class Pump implements AutoCloseable {
    final Scheduler sched;
    final Capability cap;
    final Fiber main;

    Pump() {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(1);
      sched.bindCarrier(0);
      cap = sched.caps.get(0);
      main = new Fiber(50_000, 1 << 16, false);
      main.scheduler = sched;
      main.capId = 0;
      main.mountedCap = cap;
    }

    @Override
    public void close() {
      try {
        cap.dispatchingFiber = null;
        try {
          sched.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      } catch (RuntimeException e) {
        check("sched-fiber-opt:pump-close", false, e.toString());
      }
    }
  }

  /** DONE entry with a fixed live-ref extent (overflow probe uses 3). */
  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name, int liveRefs) {
      this.self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, liveRefs, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Throwing entry: the dispatch-fault arm must record and go DONE. */
  private static final class ThrowCode extends Code {
    private final Info self = Info.block(this, 0, Abi.RETURN_POINT, "sched-fiber-opt-throw", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      throw new RuntimeException("sched-fiber-opt-boom");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Genuinely scheduled fiber on the capability scratch. */
  private static Fiber scheduledFiber(Pump p) {
    Fiber f = Fiber.newScheduledFiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.mount(p.cap);
    return f;
  }

  // ------------------------------------------------------- budgets (regression)

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  private static void checkBudgets() throws Exception {
    Map<String, Integer> fib = codeLengths(Fiber.class);
    Integer unmount = fib.get("saveAndUnmount()V");
    check("sched-fiber-opt:budget-present-unmount", unmount != null, "no saveAndUnmount Code");
    if (unmount != null) {
      check("sched-fiber-opt:budget-unmount", unmount <= 325, "saveAndUnmount=" + unmount + "B");
    }
  }

  // ------------------------------------------------------- unmount scrub (+/-)

  private static void checkUnmountRoundTrip(int liveRefs, String tag) {
    try (Pump p = new Pump()) {
      Fiber f = scheduledFiber(p);
      Object[] live = new Object[] {"sched-fiber-opt-a", "sched-fiber-opt-b", "sched-fiber-opt-c"};
      f.next = new DoneCode("sched-fiber-opt-extent-" + liveRefs, liveRefs).info(0);
      for (int i = 0; i < liveRefs; i++) {
        f.r[i] = live[i];
      }
      f.saveAndUnmount();
      check("sched-fiber-opt:unmounted-" + tag, !f.isMounted(), "still mounted");
      if (liveRefs > 0) {
        check("sched-fiber-opt:park0-" + tag, live[0].equals(f.parkR0), "parkR0=" + f.parkR0);
      }
      if (liveRefs > 1) {
        check("sched-fiber-opt:park1-" + tag, live[1].equals(f.parkR1), "parkR1=" + f.parkR1);
      }
      if (liveRefs > 2) {
        boolean overflowOk = f.savedR != null
            && f.savedR.length == liveRefs
            && live[0].equals(f.savedR[0])
            && live[1].equals(f.savedR[1])
            && live[2].equals(f.savedR[2]);
        check("sched-fiber-opt:overflow-" + tag, overflowOk,
            "savedR=" + java.util.Arrays.toString(f.savedR));
      } else {
        check("sched-fiber-opt:no-overflow-" + tag, f.savedR == null && f.savedW == null,
            "savedR=" + f.savedR + " savedW=" + f.savedW);
      }
      // The mounted prefix is scrubbed: the next fiber observes no stale refs.
      boolean prefixNull = true;
      int n = Math.min(Math.max(2, liveRefs), p.cap.scratchR.length);
      for (int i = 0; i < n; i++) {
        if (p.cap.scratchR[i] != null) {
          prefixNull = false;
        }
      }
      check("sched-fiber-opt:prefix-null-" + tag, prefixNull, "stale mounted ref");
      // Remount restores the exact pre-park prefix.
      f.mount(p.cap);
      boolean restored = f.isMounted();
      for (int i = 0; i < liveRefs && restored; i++) {
        restored = live[i].equals(f.r[i]);
      }
      check("sched-fiber-opt:restored-" + tag, restored, "r0=" + f.r[0]);
      check("sched-fiber-opt:overflow-cleared-" + tag, f.savedR == null, "savedR retained");
    }
  }

  private static void checkUnmountNoops() {
    try (Pump p = new Pump()) {
      // Standalone fibers never touch the unmount path.
      Fiber standalone = new Fiber(50_000, 1 << 16, false);
      long[] w = standalone.w;
      Object[] r = standalone.r;
      standalone.next = new DoneCode("sched-fiber-opt-standalone", 1).info(0);
      standalone.r[0] = "sched-fiber-opt-live";
      standalone.saveAndUnmount();
      check("sched-fiber-opt:standalone-noop",
          standalone.w == w && standalone.r == r && "sched-fiber-opt-live".equals(standalone.r[0]),
          "standalone lanes disturbed");
      // Double unmount is a no-op: parked slots stay stable.
      Fiber f = scheduledFiber(p);
      f.next = new DoneCode("sched-fiber-opt-double", 1).info(0);
      f.r[0] = "sched-fiber-opt-v";
      f.saveAndUnmount();
      Object park0 = f.parkR0;
      f.saveAndUnmount();
      check("sched-fiber-opt:double-unmount-noop",
          !f.isMounted() && f.parkR0 == park0, "parkR0=" + f.parkR0);
    }
  }

  // ------------------------------------------------------- poll legs (+)

  private static void checkPollLegs() {
    try (Pump p = new Pump()) {
      Fiber f = scheduledFiber(p);
      check("sched-fiber-opt:poll-clean", f.pollFlags == 0, "flags=" + f.pollFlags);
      f.deliveringAsync = true;
      f.refreshPollFlags();
      check("sched-fiber-opt:poll-delivering",
          (f.pollFlags & Fiber.POLL_DELIVERING_BIT) != 0, "flags=" + f.pollFlags);
      f.deliveringAsync = false;
      f.allocLimitEnabled = true;
      f.refreshPollFlags();
      check("sched-fiber-opt:poll-limit",
          (f.pollFlags & Fiber.POLL_LIMIT_BIT) != 0, "flags=" + f.pollFlags);
      f.allocLimitEnabled = false;
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
      check("sched-fiber-opt:poll-skip",
          (f.pollFlags & Fiber.POLL_SKIP_BIT) != 0, "flags=" + f.pollFlags);
      f.skipAsyncPoll = false;
      AsyncReq req = new AsyncReq(1L, new HsException(HsException.USER, "sched-fiber-opt-q"), "test");
      f.enqueueAsync(req);
      check("sched-fiber-opt:poll-queued-deque",
          (f.pollFlags & Fiber.POLL_QUEUED_BIT) != 0, "flags=" + f.pollFlags);
      f.drainPendingAsync();
      f.deferredAsync = new AsyncReq(2L, new HsException(HsException.USER, "sched-fiber-opt-d"), "test");
      f.refreshPollFlags();
      check("sched-fiber-opt:poll-queued-deferred",
          (f.pollFlags & Fiber.POLL_QUEUED_BIT) != 0, "flags=" + f.pollFlags);
      f.deferredAsync = null;
      f.maskedSlot = new AsyncReq(3L, new HsException(HsException.USER, "sched-fiber-opt-m"), "test");
      f.refreshPollFlags();
      check("sched-fiber-opt:poll-queued-slot",
          (f.pollFlags & Fiber.POLL_QUEUED_BIT) != 0, "flags=" + f.pollFlags);
      f.maskedSlot = null;
      f.debugStepping = true;
      f.refreshPollFlags();
      check("sched-fiber-opt:poll-debug",
          (f.pollFlags & Fiber.POLL_DEBUG_BIT) != 0, "flags=" + f.pollFlags);
      f.debugStepping = false;
      f.refreshPollFlags();
      check("sched-fiber-opt:poll-drained", f.pollFlags == 0, "flags=" + f.pollFlags);
    }
  }

  // ------------------------------------------------------- dispatch chain (+)

  private static void checkBatchChaining() {
    try (Pump p = new Pump()) {
      Fiber f1 = p.sched.newFiber(0);
      Fiber f2 = p.sched.newFiber(0);
      f1.next = new DoneCode("sched-fiber-opt-b1", 0).info(0);
      f2.next = new DoneCode("sched-fiber-opt-b2", 0).info(0);
      // Step off the ingress-tick cadence boundary so the batch may chain.
      p.cap.ingressTick = 1;
      int ran = p.sched.stepCapabilityBatch(0, null, false, 10);
      if (fast()) {
        check("sched-fiber-opt:batch-ran", ran == 2, "ran=" + ran);
        check("sched-fiber-opt:batch-done",
            f1.state == FiberState.DONE && f2.state == FiberState.DONE,
            f1.state + "/" + f2.state);
      } else {
        check("sched-fiber-opt:batch-fallback", ran == 1, "ran=" + ran);
        int doneCount = (f1.state == FiberState.DONE ? 1 : 0)
            + (f2.state == FiberState.DONE ? 1 : 0);
        check("sched-fiber-opt:batch-fallback-one", doneCount == 1, "done=" + doneCount);
      }
    }
  }

  private static void checkMvarHandoff() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = scheduledFiber(p);
      w.pushInfo(Stop.frame(0, 1));
      w.next = ContinueResume.frame();
      p.cap.dispatchingFiber = w;
      int takeSt = mv.take(w);
      check("sched-fiber-opt:mvar-park",
          takeSt == Abi.BLOCK && w.blockedOn == mv, "st=" + takeSt);
      if (takeSt != Abi.BLOCK) {
        return;
      }
      Fiber putter = scheduledFiber(p);
      p.cap.dispatchingFiber = putter;
      putter.r[1] = Integer.valueOf(7);
      int putSt = mv.put(putter);
      check("sched-fiber-opt:mvar-put", putSt == Abi.CONTINUE, "st=" + putSt);
      check("sched-fiber-opt:mvar-woken",
          w.state == FiberState.READY && Integer.valueOf(7).equals(w.readHandoffRef(0)),
          "state=" + w.state + " r0=" + w.readHandoffRef(0));
      check("sched-fiber-opt:mvar-quiet", p.cap.inbox.isEmpty(), "inbox=" + p.cap.inbox.size());
      // Re-dispatch through the real scheduler path (mount → run → unmount →
      // terminal finish) until the woken fiber completes. The test-held
      // dispatch marker is released first: direct harness calls never owned
      // a dispatch, and a stale marker would refuse the scheduler's entry.
      p.cap.dispatchingFiber = null;
      for (int i = 0; i < 10 && w.state != FiberState.DONE; i++) {
        if (!p.sched.stepCapability(0)) {
          break;
        }
      }
      // The value was pinned pre-dispatch by mvar-woken above; in fast
      // mode the terminal finish releases DONE storage by design, so the
      // post-DONE leg asserts completion only (both profiles identical).
      check("sched-fiber-opt:mvar-done", w.state == FiberState.DONE, "state=" + w.state);
    }
  }

  // ------------------------------------------------------- death drain (-)

  private static void checkPendingDoneDrains() {
    try (Pump p = new Pump()) {
      Fiber f = p.sched.newFiber(0);
      f.next = new DoneCode("sched-fiber-opt-drain", 0).info(0);
      // Skip async polling so the queued request survives dispatch: the
      // exact slow death drain must then RELEASE it (a live unmasked fiber
      // would instead have it raised mid-dispatch, which is the delivery
      // path, not the death drain).
      f.skipAsyncPoll = true;
      AsyncReq req = p.sched.async.prepare(
          new HsException(HsException.USER, "sched-fiber-opt-lost"), "test", null);
      f.enqueueAsync(req);
      boolean stepped = p.sched.stepCapability(0);
      check("sched-fiber-opt:drain-stepped", stepped, "no dispatch");
      check("sched-fiber-opt:drain-done", f.state == FiberState.DONE, "state=" + f.state);
      check("sched-fiber-opt:drain-released",
          req.state() == AsyncReq.State.RELEASED, "req=" + req.state());
      check("sched-fiber-opt:drain-empty", !f.hasPendingAsync(), "pending residue");
    }
  }

  private static void checkRecycleDeclinesLive() {
    try (Pump p = new Pump()) {
      Fiber live = p.sched.newFiber(0);
      check("sched-fiber-opt:recycle-not-quiescent",
          !live.isQuiescentForCarrierReuse(), "live fiber looks recyclable");
      p.sched.maybeRecycleCarrier(live);
      check("sched-fiber-opt:recycle-declined", !live.inCarrierPool, "live fiber pooled");
    }
  }

  private static void checkFaultDone() {
    try (Pump p = new Pump()) {
      Fiber f = p.sched.newFiber(0);
      f.next = new ThrowCode().info(0);
      boolean stepped = p.sched.stepCapability(0);
      check("sched-fiber-opt:fault-stepped", stepped, "no dispatch");
      check("sched-fiber-opt:fault-done", f.state == FiberState.DONE, "state=" + f.state);
      check("sched-fiber-opt:fault-recorded",
          f.faultMessage() != null && f.faultMessage().contains("sched-fiber-opt-boom"),
          "fault=" + f.faultMessage());
    }
  }

  public static int run() {
    failures = 0;
    quietOk = 0;
    try {
      checkBudgets();
    } catch (Throwable t) {
      check("sched-fiber-opt:budgets-ran", false, t.toString());
    }
    try {
      checkUnmountRoundTrip(0, "zero");
      checkUnmountRoundTrip(1, "one");
      checkUnmountRoundTrip(2, "two");
      checkUnmountRoundTrip(3, "overflow");
      checkUnmountNoops();
    } catch (Throwable t) {
      check("sched-fiber-opt:unmount-ran", false, t.toString());
    }
    try {
      checkPollLegs();
    } catch (Throwable t) {
      check("sched-fiber-opt:poll-ran", false, t.toString());
    }
    try {
      checkBatchChaining();
      checkMvarHandoff();
    } catch (Throwable t) {
      check("sched-fiber-opt:chain-ran", false, t.toString());
    }
    try {
      checkPendingDoneDrains();
      checkRecycleDeclinesLive();
      checkFaultDone();
    } catch (Throwable t) {
      check("sched-fiber-opt:negative-ran", false, t.toString());
    }
    return failures;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
    System.out.println("ok sched-fiber-opt:quiet-steps " + quietOk);
    System.out.println("sched-fiber-opt-cases ok");
  }
}
