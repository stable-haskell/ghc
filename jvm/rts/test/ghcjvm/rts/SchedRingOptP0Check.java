// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.reflect.Method;
import java.util.HashMap;
import java.util.Map;

/**
 * Scheduler ring/dispatcher fast-path check (P0 lane
 * {@code perf(scheduler-ring-opt)}): fused yield requeue, wake-gate ground
 * truth, and the cheapest-first batch gate.
 *
 * <p>Slice: {@link Scheduler#readyLocked} (the lock-held half of {@link
 * Scheduler#ready}, used by the fused YIELD epilogues and the lock-held
 * throwTo/idle legs instead of a reentrant {@code RtsLock} acquisition);
 * the {@code postHandoffWakeLocked} / {@code tryDirectWakeLocked} gates
 * test the exact {@code inbox.isEmpty()} read instead of the {@code
 * inboxPending} hint (See Note [Wake-Gate Ground Truth]); and the {@code
 * stepCapabilityBatch} gate evaluates structural legs before the
 * profile probes. All three are 100% general-purpose: no benchmark,
 * symbol, or workload names anywhere on these paths (INV-QUAL-006), and
 * timer, async-delivery, and capability-affinity legs are untouched
 * (INV-RTS-001/002/004).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad:
 *
 * <ul>
 *   <li>Regression (fails before the slice): {@code readyLocked} is absent
 *   before the slice (reflective lookup fails); a direct wake with a stale
 *   {@code inboxPending} hint over an empty inbox takes the bypass after
 *   the slice (READY, empty inbox) and the allocating inbox fallback before
 *   it (BLOCKED, fallback message queued); the audited methods stay under
 *   their C2 budgets.
 *   <li>Positive ({@code +}): {@code readyLocked} agrees with {@code
 *   ready} on the full owner/state/token refusal matrix; YIELD fibers chain
 *   through the fused batch epilogue with zero loss; FIFO dequeue order
 *   holds; MVar take/put hand-off completes with the exact value and a
 *   quiet inbox; same-capability unmasked {@code throwTo} to a RUNNING
 *   fiber still delivers synchronously; multi-capability wakes still take
 *   the message fallback.
 *   <li>Negative ({@code -}): a stale wake token is a pure no-op (refused
 *   and counted, fiber stays BLOCKED); a null wake target throws {@code
 *   NullPointerException}; a bad {@code capId} throws {@code
 *   IllegalArgumentException}; DONE and unbound fibers refuse requeue.
 * </ul>
 */
public final class SchedRingOptP0Check {
  private SchedRingOptP0Check() {}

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
        check("sched-ring-opt:pump-close", false, e.toString());
      }
    }
  }

  private static Fiber scheduledParkedFiber(Pump p) {
    Fiber f = Fiber.newScheduledFiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    f.mount(p.cap);
    return f;
  }

  private static void parkTake(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    int st = mv.take(w);
    qcheck("sched-ring-opt:park", st == Abi.BLOCK && w.blockedOn == mv, "state=" + w.state);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park");
    }
  }

  private static void putValue(Pump p, Fiber w, MVar mv, Object v) {
    p.cap.dispatchingFiber = w;
    w.r[1] = v;
    int st = mv.put(w);
    qcheck("sched-ring-opt:put", st == Abi.CONTINUE, "v=" + v);
    if (st != Abi.CONTINUE) {
      throw new IllegalStateException("put failed");
    }
  }

  /**
   * YIELD-ing body that posts one self wake first: the pending inbox forces
   * the non-fused slow finish (and its lock-held requeue) instead of the
   * fused epilogue, then DONE. The self wake is a no-op on drain (the fiber
   * is RUNNING, never BLOCKED), so end state matches the plain YIELD leg.
   */
  private static final class YieldPostCode extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "sched-ring-opt-yield-post", 0, 0, 0, 0);
    boolean posted;

    @Override
    public int run(int label, Fiber f) {
      if (!posted) {
        posted = true;
        f.scheduler.postToOwner(f, new MessageWakeup(f, new Object()));
        return Abi.YIELD;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** YIELD-ing body: returns YIELD {@code n} times, then DONE. */
  private static final class YieldCode extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "sched-ring-opt-yield", 0, 0, 0, 0);
    int yieldsLeft;

    YieldCode(int n) {
      yieldsLeft = n;
    }

    @Override
    public int run(int label, Fiber f) {
      if (yieldsLeft-- > 0) {
        return Abi.YIELD;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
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

  private static void budget(Map<String, Integer> codes, String key, String tag, int bound) {
    Integer v = codes.get(key);
    check("sched-ring-opt:budget-present-" + tag, v != null, "no Code for " + key);
    if (v != null) {
      check("sched-ring-opt:budget-" + tag, v <= bound, key + "=" + v + "B (bound " + bound + "B)");
    }
  }

  private static void checkBudgets() throws Exception {
    Map<String, Integer> sched = codeLengths(Scheduler.class);
    Map<String, Integer> fib = codeLengths(Fiber.class);
    budget(sched, "readyLocked(Lghcjvm/rts/Fiber;)Z", "ready-locked", 325);
    budget(sched, "postHandoffWakeLocked(Lghcjvm/rts/Fiber;Ljava/lang/Object;)V",
        "handoff-wake", 325);
    budget(sched, "tryDirectWakeLocked(Lghcjvm/rts/Fiber;Ljava/lang/Object;Lghcjvm/rts/Blocker;)Z",
        "direct-wake", 325);
    budget(sched, "stepCapabilityBatch(ILghcjvm/rts/Fiber;ZI)I", "step-batch", 325);
    budget(sched, "ready(Lghcjvm/rts/Fiber;)Z", "ready", 325);
    budget(fib, "saveAndUnmount()V", "unmount", 325);
    Integer batch = null;
    for (Map.Entry<String, Integer> e : sched.entrySet()) {
      if (e.getKey().startsWith("runFastDispatchBatch(")) {
        batch = e.getValue();
      }
    }
    check("sched-ring-opt:budget-present-batch", batch != null, "no runFastDispatchBatch Code");
    if (batch != null) {
      check("sched-ring-opt:budget-batch", batch <= 300, "runFastDispatchBatch=" + batch + "B");
    }
  }

  // ------------------------------------------------------- regression: stale-hint bypass

  /**
   * A direct wake with a stale {@code inboxPending} hint over an empty
   * inbox still takes the zero-allocation bypass (See Note [Wake-Gate
   * Ground Truth]). Before the slice the hint leg forced the allocating
   * inbox fallback (waiter stays BLOCKED, fallback message queued).
   */
  private static void checkStaleHintBypass() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = scheduledParkedFiber(p);
      parkTake(p, w, mv);
      // Stale hint: raised with no message behind it (empty inbox).
      p.cap.inboxPending = true;
      qcheck("sched-ring-opt:stale-hint-armed",
          p.cap.inbox.isEmpty() && p.cap.inboxPending, "setup broken");
      putValue(p, p.main, mv, Integer.valueOf(7));
      check("sched-ring-opt:stale-hint-ready",
          w.state == FiberState.READY && Integer.valueOf(7).equals(w.readHandoffRef(0)),
          "state=" + w.state + " r0=" + w.readHandoffRef(0));
      check("sched-ring-opt:stale-hint-quiet", p.cap.inbox.isEmpty(),
          "inbox=" + p.cap.inbox.size());
      check("sched-ring-opt:stale-hint-waiters", mv.waiters() == 0,
          "waiters=" + mv.waiters());
      p.cap.dispatchingFiber = null;
    }
  }

  // ------------------------------------------------------- positive: readyLocked equivalence

  private static Method readyLockedHandle() throws Exception {
    Method m = Scheduler.class.getDeclaredMethod("readyLocked", Fiber.class);
    m.setAccessible(true);
    return m;
  }

  private static boolean invokeReadyLocked(Method h, Scheduler s, Fiber f) throws Exception {
    return (Boolean) h.invoke(s, f);
  }

  /**
   * {@code readyLocked} agrees with {@code ready} on the full refusal
   * matrix (See Note [Fused Yield Requeue]). Fails before the slice: the
   * method does not exist.
   */
  private static void checkReadyLockedEquivalence() {
    Method h;
    try {
      h = readyLockedHandle();
    } catch (Exception e) {
      check("sched-ring-opt:ready-locked-present", false, e.toString());
      return;
    }
    check("sched-ring-opt:ready-locked-present", true, "");
    // Case 1: unbound carrier refuses.
    {
      RtsSwitchPoints.resetForTests();
      Scheduler s = new Scheduler(1);
      try {
        Fiber f = s.newFiber(0);
        boolean a = s.ready(f);
        boolean b = invokeReadyLocked(h, s, f);
        check("sched-ring-opt:equiv-unbound", !a && !b, "ready=" + a + " locked=" + b);
      } catch (Exception e) {
        check("sched-ring-opt:equiv-unbound-ran", false, e.toString());
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
    try (Pump p = new Pump()) {
      // Case 2: DONE refuses.
      {
        Fiber f = p.sched.newFiber(0);
        f.state = FiberState.DONE;
        boolean a = p.sched.ready(f);
        boolean b = invokeReadyLocked(h, p.sched, f);
        check("sched-ring-opt:equiv-done", !a && !b, "ready=" + a + " locked=" + b);
        p.sched.block(f);
      }
      // Case 3: BLOCKED with a live token refuses.
      {
        Fiber f = p.sched.newFiber(0);
        f.state = FiberState.BLOCKED;
        f.waitToken = new Object();
        boolean a = p.sched.ready(f);
        boolean b = invokeReadyLocked(h, p.sched, f);
        check("sched-ring-opt:equiv-blocked", !a && !b, "ready=" + a + " locked=" + b);
        f.waitToken = null;
        f.state = FiberState.RUNNING;
        p.sched.block(f);
      }
      // Case 4: RUNNING with a stale token refuses.
      {
        Fiber f = p.sched.newFiber(0);
        f.waitToken = new Object();
        boolean a = p.sched.ready(f);
        boolean b = invokeReadyLocked(h, p.sched, f);
        check("sched-ring-opt:equiv-token", !a && !b, "ready=" + a + " locked=" + b);
        f.waitToken = null;
        p.sched.block(f);
      }
      // Case 5: clean RUNNING requeues exactly once.
      {
        Fiber f = p.sched.newFiber(0);
        boolean a = p.sched.ready(f);
        boolean b = invokeReadyLocked(h, p.sched, f);
        check("sched-ring-opt:equiv-ok", a && b, "ready=" + a + " locked=" + b);
        Fiber first = p.sched.takeNext(p.cap);
        Fiber second = p.sched.takeNext(p.cap);
        check("sched-ring-opt:equiv-once", first == f && second == null,
            "first=" + first + " second=" + second);
      }
      // Case 6: unbound (after unbind) refuses.
      {
        p.sched.unbindCarrier(0);
        Fiber f = p.sched.newFiber(0);
        boolean a = p.sched.ready(f);
        boolean b = invokeReadyLocked(h, p.sched, f);
        check("sched-ring-opt:equiv-unbound2", !a && !b, "ready=" + a + " locked=" + b);
        p.sched.bindCarrier(0);
        p.sched.block(f);
      }
    } catch (Exception e) {
      check("sched-ring-opt:equiv-ran", false, e.toString());
    }
  }

  // ------------------------------------------------------- positive: yield chaining

  /** YIELD fibers chain through the fused batch epilogue with zero loss. */
  private static void checkYieldChaining() {
    try (Pump p = new Pump()) {
      Fiber a = p.sched.newFiber(0);
      Fiber b = p.sched.newFiber(0);
      Fiber c = p.sched.newFiber(0);
      YieldCode ya = new YieldCode(3);
      YieldCode yb = new YieldCode(5);
      YieldPostCode yc = new YieldPostCode();
      a.next = ya.info(0);
      b.next = yb.info(0);
      c.next = yc.info(0);
      p.cap.ingressTick = 1;
      int guard = 0;
      while ((a.state != FiberState.DONE || b.state != FiberState.DONE
          || c.state != FiberState.DONE) && guard++ < 100) {
        p.sched.stepCapabilityBatch(0, null, false, 16);
      }
      check("sched-ring-opt:yield-done",
          a.state == FiberState.DONE && b.state == FiberState.DONE
              && c.state == FiberState.DONE,
          "a=" + a.state + " b=" + b.state + " c=" + c.state);
      check("sched-ring-opt:yield-count", ya.yieldsLeft == -1 && yb.yieldsLeft == -1,
          "ya=" + ya.yieldsLeft + " yb=" + yb.yieldsLeft);
      check("sched-ring-opt:yield-slow-finish-done", yc.posted && c.state == FiberState.DONE,
          "posted=" + yc.posted + " c=" + c.state);
    }
  }

  /** FIFO dequeue order is preserved across the fused paths. */
  private static void checkFifoOrder() {
    try (Pump p = new Pump()) {
      Fiber f1 = p.sched.newFiber(0);
      Fiber f2 = p.sched.newFiber(0);
      Fiber f3 = p.sched.newFiber(0);
      check("sched-ring-opt:fifo",
          p.sched.takeNext(p.cap) == f1
              && p.sched.takeNext(p.cap) == f2
              && p.sched.takeNext(p.cap) == f3
              && p.sched.takeNext(p.cap) == null,
          "dequeue order drifted");
    }
  }

  /** MVar hand-off completes with the exact value and a quiet inbox. */
  private static void checkMvarHandoffExact() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = scheduledParkedFiber(p);
      parkTake(p, w, mv);
      putValue(p, p.main, mv, Integer.valueOf(41));
      check("sched-ring-opt:handoff-value",
          w.state == FiberState.READY && Integer.valueOf(41).equals(w.readHandoffRef(0)),
          "state=" + w.state);
      check("sched-ring-opt:handoff-quiet", p.cap.inbox.isEmpty(),
          "inbox=" + p.cap.inbox.size());
      p.cap.dispatchingFiber = null;
    }
  }

  /** Same-capability unmasked throwTo to a RUNNING fiber delivers. */
  private static void checkThrowToDirectStillDelivers() {
    try (Pump p = new Pump()) {
      Fiber sender = p.sched.newFiber(0);
      Fiber target = p.sched.newFiber(0);
      HsException ex = new HsException(HsException.USER, "sched-ring-opt-throw");
      String result = p.sched.throwTo(sender, target, ex);
      check("sched-ring-opt:throwto-delivered", "delivered".equals(result), "got=" + result);
      check("sched-ring-opt:throwto-raised",
          target.deliveringAsync && target.raised == ex,
          "delivering=" + target.deliveringAsync);
      p.sched.block(sender);
      p.sched.block(target);
    }
  }

  /** Multi-capability wakes still take the message fallback (safety). */
  private static void checkMultiCapFallback() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(2);
    try {
      s.bindCarrier(0);
      Capability c0 = s.caps.get(0);
      MVar mv = new MVar();
      Fiber w = Fiber.newScheduledFiber(50_000, 1 << 16, false);
      w.scheduler = s;
      w.capId = 0;
      w.pushInfo(Stop.frame(0, 1));
      w.next = ContinueResume.frame();
      w.mount(c0);
      c0.dispatchingFiber = w;
      int st = mv.take(w);
      qcheck("sched-ring-opt:multicap-park", st == Abi.BLOCK && w.blockedOn == mv, "st=" + st);
      if (st != Abi.BLOCK) {
        return;
      }
      Fiber putter = new Fiber(50_000, 1 << 16, false);
      putter.scheduler = s;
      putter.capId = 0;
      putter.mountedCap = c0;
      c0.dispatchingFiber = putter;
      putter.r[1] = Integer.valueOf(9);
      int pst = mv.put(putter);
      qcheck("sched-ring-opt:multicap-put", pst == Abi.CONTINUE, "st=" + pst);
      check("sched-ring-opt:multicap-fallback",
          w.state == FiberState.BLOCKED && !c0.inbox.isEmpty(),
          "state=" + w.state + " inbox=" + c0.inbox.size());
      // The fallback message still completes the hand-off on drain.
      c0.dispatchingFiber = null;
      s.unbindCarrier(0);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Already unbound above; idempotent cleanup.
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------------------------------------------- negative: refusals

  /**
   * A stale wake token is a pure no-op: the direct gate declines to the
   * inbox fallback, and the owner drain refuses it (counted) without
   * touching the parked fiber.
   */
  private static void checkStaleWakeNoop() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = scheduledParkedFiber(p);
      parkTake(p, w, mv);
      int before = p.sched.staleWakeRefused;
      p.sched.postHandoffWakeLocked(w, new Object());
      check("sched-ring-opt:stale-fallback",
          w.state == FiberState.BLOCKED && !p.cap.inbox.isEmpty(),
          "state=" + w.state + " inbox=" + p.cap.inbox.size());
      p.cap.dispatchingFiber = null;
      p.sched.drainOwnerInbox(p.cap);
      check("sched-ring-opt:stale-noop",
          w.state == FiberState.BLOCKED && w.blockedOn == mv
              && p.sched.staleWakeRefused == before + 1,
          "state=" + w.state + " refused=" + p.sched.staleWakeRefused);
      mv.cancel(w);
    }
  }

  private static void checkRefusalShapes() {
    try (Pump p = new Pump()) {
      // Null wake target throws.
      try {
        p.sched.postHandoffWakeLocked(null, new Object());
        check("sched-ring-opt:neg-null", false, "no throw");
      } catch (NullPointerException e) {
        check("sched-ring-opt:neg-null", true, "");
      }
      // Bad capId throws.
      try {
        Fiber f = p.sched.newFiber(0);
        f.capId = 99;
        p.sched.postHandoffWakeLocked(f, new Object());
        check("sched-ring-opt:neg-cap", false, "no throw");
      } catch (IllegalArgumentException e) {
        check("sched-ring-opt:neg-cap", true, "");
      }
      // DONE fiber refuses requeue through both entries.
      try {
        Method h = readyLockedHandle();
        Fiber f = p.sched.newFiber(0);
        f.state = FiberState.DONE;
        boolean a = p.sched.ready(f);
        boolean b = invokeReadyLocked(h, p.sched, f);
        check("sched-ring-opt:neg-done", !a && !b, "ready=" + a + " locked=" + b);
      } catch (Exception e) {
        check("sched-ring-opt:neg-done-ran", false, e.toString());
      }
    }
  }

  public static int run() {
    failures = 0;
    quietOk = 0;
    try {
      checkBudgets();
    } catch (Throwable t) {
      check("sched-ring-opt:budgets-ran", false, t.toString());
    }
    try {
      checkStaleHintBypass();
    } catch (Throwable t) {
      check("sched-ring-opt:stale-hint-ran", false, t.toString());
    }
    try {
      checkReadyLockedEquivalence();
    } catch (Throwable t) {
      check("sched-ring-opt:equiv-ran", false, t.toString());
    }
    try {
      checkYieldChaining();
      checkFifoOrder();
      checkMvarHandoffExact();
    } catch (Throwable t) {
      check("sched-ring-opt:chain-ran", false, t.toString());
    }
    try {
      checkThrowToDirectStillDelivers();
      checkMultiCapFallback();
    } catch (Throwable t) {
      check("sched-ring-opt:safety-ran", false, t.toString());
    }
    try {
      checkStaleWakeNoop();
      checkRefusalShapes();
    } catch (Throwable t) {
      check("sched-ring-opt:negative-ran", false, t.toString());
    }
    return failures;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
    System.out.println("ok sched-ring-opt:quiet-steps " + quietOk);
    System.out.println("sched-ring-opt-cases ok");
  }
}
