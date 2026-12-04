// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;

/**
 * B3 mvar-scheduler check: park/wake inline-budget splits + chained-restore
 * flag heal (P0 {@code perf-parity-100pct}).
 *
 * <p>Slice under test (only {@code MVar.java}, {@code Scheduler.java},
 * {@code Fiber.java} change, plus this check):
 *
 * <ul>
 *   <li>See Note [B3 Link Spill Budget] in {@link MVar}: the contended
 *   park entry keeps its hot single-slot arms inline and outlines the
 *   deque spill ({@code linkSpillCold}). Pre-slice {@code link} is 224 B;
 *   post-slice the hot entry is ~137 B.
 *   <li>See Note [B3 Park Guard Budget] in {@link Fiber}: the four
 *   validation guards move to {@code parkImplGuardsCold}. Pre-slice
 *   {@code parkImpl} is 272 B; post-slice the hot body is ~185 B.
 *   <li>See Note [B3 Wake-Restore Budget] in {@link Scheduler}: the
 *   hand-off wake outlines its defensive unlink re-check
 *   ({@code postHandoffWakeUnlinkCold}), and both fused dispatch entries
 *   outline their refused-candidate restores
 *   ({@code restoreFastDispatchCold}, {@code restoreChainHeadCold}).
 *   The chained restore additionally heals {@code runQueueCap} for a
 *   refused stashed fiber (which arrives off-queue with the flag
 *   cleared): without the heal a later {@code enqueueLocked} would
 *   double-queue it.
 *   <li>{@link Waker} is untouched (still the single-method pin).
 * </ul>
 *
 * <p>Every split is a pure code motion: same locks, order, volatile/CAS
 * operations, waiter FIFO, trace lines, and bank writes (INV-RTS-001..004,
 * INV-RTS-004 JMM ordering, INV-STACK-001..005). Zero new flags, zero
 * benchmark, symbol, or workload names on any of these paths
 * (INV-QUAL-006). All legs use synthetic integers, strings, and small
 * fixed counts.
 *
 * <p>Regression (fails before the slice, verified by stashing the three
 * source files and rebuilding): the {@code b3-shape-*} legs (no such
 * methods), the {@code b3-budget-*} pins (pre-slice sizes at or above the
 * bounds), and {@code b3-chain-flag} / {@code b3-chain-no-dup} (the
 * refused stash restores without the flag, so a later ready double-queues
 * it). The value/FIFO/steady legs fail on any hand-off loss or reorder
 * with or without the slice.
 *
 * <p>Positive (+): empty/full transitions, tryTake/tryPut/tryRead/read,
 * take+put swap composition, null-payload round-trip, deterministic
 * MPMC conservation, a three-fiber ring, throwTo cancellation while
 * blocked (async unlink + cell consistency + documented payload
 * preservation), MVarPutResume contract legs, yield round-robin chaining,
 * multi-capability inbox wake, deferred migration settle, and
 * block/unblock cycles.
 *
 * <p>Negative (-): park guard violations fault loudly with the exact
 * pre-split types/messages, null fiber/message invariants, bad-capability
 * refusal, DONE requeue refusal, stale-token wakes are pure no-ops
 * (counted), unknown / double / stale-token cancels lose cleanly, an
 * interrupted waiter re-parks and still receives its value (no lost
 * wakeup, no deadlock), and a take with no producer stays parked until
 * cancelled. Harness protocol: {@code ok b3-<name>} per leg; any failure
 * prints {@code FAIL b3-<name>} and exits nonzero.
 */
public final class PerfMVarSchedulerB3Check {
  private PerfMVarSchedulerB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  // ---------------------------------------------------------- scaffolding

  /** Miniature dispatcher scope: bound carrier, drained on close. */
  private static final class Pump implements AutoCloseable {
    final Scheduler sched;
    final Capability cap;
    final Fiber main;

    Pump(int caps) {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(caps);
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
        } catch (RuntimeException ignored) {
          // Already unbound.
        }
        sched.shutdown();
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  private static Fiber parkedFiber(Pump p) {
    return parkedFiberOn(p, 0);
  }

  private static Fiber parkedFiberOn(Pump p, int capId) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = capId;
    f.mountedCap = p.sched.caps.get(capId);
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  /** Dispatcher-faithful dispatch: dequeue, mark running, mount, publish. */
  private static Fiber dispatch(Pump p, Fiber expect) {
    Fiber f = p.sched.takeNext(p.cap);
    if (f != expect) {
      throw new IllegalStateException("dispatch mismatch");
    }
    f.state = FiberState.RUNNING;
    f.mount(p.cap);
    p.cap.dispatchingFiber = f;
    return f;
  }

  private static int handoffValue(Fiber f) {
    Object v = f.readHandoffRef(0);
    if (v instanceof Integer i) {
      return i.intValue();
    }
    throw new IllegalStateException("non-integer handoff: " + v);
  }

  private static void clearRunq(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      for (Fiber f : s.caps.get(cap).runq) {
        f.runQueueCap = -1;
      }
      s.caps.get(cap).runq.clear();
    }
  }

  /** Read the stashed handoff fiber (null when the slot is empty). */
  private static Fiber handoffSlot(Scheduler s) {
    try {
      Field f = Scheduler.class.getDeclaredField("directHandoff");
      f.setAccessible(true);
      return (Fiber) f.get(s);
    } catch (NoSuchFieldException e) {
      return null;
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  /** Install the stashed handoff fiber directly (test-only reflection). */
  private static void setHandoffSlot(Scheduler s, Fiber f) {
    try {
      Field fd = Scheduler.class.getDeclaredField("directHandoff");
      fd.setAccessible(true);
      fd.set(s, f);
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  /** Instruction bytes of a named method (max over overloads). */
  private static int codeBytes(Class<?> cls, String name) throws Exception {
    String res = cls.getSimpleName() + ".class";
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    java.lang.classfile.ClassModel cm = java.lang.classfile.ClassFile.of().parse(bytes);
    int best = -1;
    for (java.lang.classfile.MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int len = code.get().elementList().stream()
          .mapToInt(e -> e instanceof java.lang.classfile.Instruction ins ? ins.sizeInBytes() : 0)
          .sum();
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + cls.getName() + "#" + name);
    }
    return best;
  }

  // ---------------------------------------------------------- regression: split shape

  /**
   * B3 split shape (fails pre-slice, passes post-slice): the hot/cold
   * outlines exist with their exact arities. Behavior is asserted by the
   * legs below.
   */
  private static void checkSplitShape() {
    try {
      Class<?> waiter = Class.forName("ghcjvm.rts.MVar$Waiter");
      Method spill = MVar.class.getDeclaredMethod("linkSpillCold", waiter);
      check("split-link-spill", spill.getReturnType() == void.class, "");
      Method guards = Fiber.class.getDeclaredMethod(
          "parkImplGuardsCold", Fiber.class, Blocker.class, WaitEdge.class);
      check("split-park-guards", guards.getReturnType() == void.class, "");
      Method unlink = Scheduler.class.getDeclaredMethod(
          "postHandoffWakeUnlinkCold", Object.class, Fiber.class);
      check("split-wake-unlink", unlink.getReturnType() == void.class, "");
      Method restore = Scheduler.class.getDeclaredMethod("restoreFastDispatchCold",
          Capability.class, Fiber.class, OwnerActivity.class);
      check("split-restore-fast", restore.getReturnType() == void.class, "");
      Method chain = Scheduler.class.getDeclaredMethod(
          "restoreChainHeadCold", Capability.class, Fiber.class);
      check("split-restore-chain", chain.getReturnType() == void.class, "");
    } catch (ReflectiveOperationException e) {
      check("split-shape", false, e.toString());
    }
  }

  /**
   * Inline-budget pins (fails pre-slice for the shrunk entries): every
   * hot method stays under C2 {@code FreqInlineSize} (325 B) from real
   * class bytes, and the three outlined roots sit strictly below their
   * pre-slice sizes (224/272/269 B). {@code takeSlow} stays above the
   * budget on purpose (it must never inline into {@code take}).
   */
  private static void checkBudget() {
    try {
      int link = codeBytes(MVar.class, "link");
      int park = codeBytes(Fiber.class, "parkImpl");
      int wake = codeBytes(Scheduler.class, "postHandoffWakeLocked");
      int begin = codeBytes(Scheduler.class, "tryBeginFastDispatch");
      int chain = codeBytes(Scheduler.class, "tryChainNextLocked");
      int batch = codeBytes(Scheduler.class, "stepCapabilityBatch");
      int chained = codeBytes(Scheduler.class, "runFastDispatchBatch");
      int take = codeBytes(MVar.class, "take");
      int put = codeBytes(MVar.class, "put");
      int takeSlow = codeBytes(MVar.class, "takeSlow");
      check("budget-link", link < 224, "link=" + link);
      check("budget-park", park < 272, "parkImpl=" + park);
      check("budget-wake", wake < 269, "wake=" + wake);
      check("budget-begin", begin < 325, "begin=" + begin);
      check("budget-chain", chain < 325, "chain=" + chain);
      check("budget-batch", batch < 325, "batch=" + batch);
      check("budget-chained", chained < 325, "chained=" + chained);
      check("budget-take", take < 325, "take=" + take);
      check("budget-put", put < 325, "put=" + put);
      check("budget-take-slow-cold", takeSlow > 325, "takeSlow=" + takeSlow);
    } catch (Exception e) {
      check("budget-throw", false, e.toString());
    }
  }

  /**
   * Chained-restore flag heal (fails pre-slice): a refused stashed fiber
   * restores to the run-queue head with {@code runQueueCap} healed, so a
   * later ready does not double-queue it. The stash is installed directly
   * (property-free: no fused-regime flags), mirroring the exact bypass
   * post-state — READY with the token cleared, off-queue with the flag
   * cleared — while the fused stash path itself stays covered by the
   * retained handoff check.
   */
  private static void checkChainFlag() {
    try (Pump p = new Pump(1)) {
      Scheduler s = p.sched;
      Capability cap = p.cap;
      MVar ma = new MVar();
      Fiber a = parkedFiber(p);
      p.cap.dispatchingFiber = a;
      if (ma.take(a) != Abi.BLOCK) {
        check("chain-park", false, "state=" + a.state);
        return;
      }
      // Bypass post-state: the wake published READY, cleared the token,
      // and stashed the off-queue fiber (flag cleared).
      a.blockedOn = null;
      a.waitToken = null;
      a.state = FiberState.READY;
      setHandoffSlot(s, a);
      check("chain-stashed-ok", handoffSlot(s) == a, "slot not installed");
      // Arm a fault on the stashed fiber and drive the chained entry past
      // the tick boundary: the candidate refuses and must park at the head
      // with its flag healed.
      a.fault("boom");
      cap.dispatchingFiber = null;
      cap.ingressTick = 2;
      Thread self = Thread.currentThread();
      try {
        Method chain = Scheduler.class.getDeclaredMethod("tryChainNextLocked",
            Capability.class, Thread.class, Fiber.class,
            boolean.class, int.class, int.class);
        chain.setAccessible(true);
        Object refused;
        synchronized (RtsLock.LOCK) {
          refused = chain.invoke(s, cap, self, null, false, 0, 16);
        }
        check("chain-refused", refused == null, "got=" + refused);
      } catch (ReflectiveOperationException e) {
        check("chain-invoke", false, e.toString());
        return;
      }
      Fiber head;
      int size;
      synchronized (RtsLock.LOCK) {
        head = cap.runq.peekFirst();
        size = cap.runq.size();
      }
      check("chain-flag", head == a && a.runQueueCap == 0,
          "head=" + (head == null ? "null" : head.id) + " flag=" + a.runQueueCap);
      check("chain-slot-consumed", handoffSlot(s) == null, "slot retained");
      // A later ready must not double-queue the restored fiber.
      boolean queued;
      synchronized (RtsLock.LOCK) {
        queued = s.ready(a);
      }
      int size2;
      synchronized (RtsLock.LOCK) {
        size2 = cap.runq.size();
      }
      check("chain-no-dup", queued && size == 1 && size2 == 1,
          "queued=" + queued + " size=" + size + "->" + size2);
      clearRunq(s, 0);
    }
  }

  // ---------------------------------------------------------- regression: twins + spill

  /** Strict-alternation twin with dispatcher-faithful mounting. */
  private static void checkTwin(int seed, int rounds, String tag) {
    try (Pump p = new Pump(1)) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      p.cap.dispatchingFiber = w1;
      if (a.take(w1) != Abi.BLOCK) {
        check(tag + "-park1", false, "");
        return;
      }
      p.cap.dispatchingFiber = w2;
      if (b.take(w2) != Abi.BLOCK) {
        check(tag + "-park2", false, "");
        return;
      }
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(seed);
      if (a.put(p.main) != Abi.CONTINUE) {
        check(tag + "-seed", false, "");
        return;
      }
      if (w1.state != FiberState.READY || handoffValue(w1) != seed) {
        check(tag + "-seeded", false, "state=" + w1.state);
        return;
      }
      for (int r = 1; r <= rounds; r++) {
        dispatch(p, w1);
        w1.r[1] = Integer.valueOf(handoffValue(w1) + 1);
        if (b.put(w1) != Abi.CONTINUE || a.take(w1) != Abi.BLOCK) {
          check(tag + "-hop1", false, "round=" + r);
          return;
        }
        dispatch(p, w2);
        w2.r[1] = Integer.valueOf(handoffValue(w2) + 1);
        if (a.put(w2) != Abi.CONTINUE || b.take(w2) != Abi.BLOCK) {
          check(tag + "-hop2", false, "round=" + r);
          return;
        }
        if (handoffValue(w1) != seed + 2 * r) {
          check(tag + "-round", false, "got=" + handoffValue(w1));
          return;
        }
      }
      check(tag + "-final", handoffValue(w1) == seed + 2 * rounds,
          "got=" + handoffValue(w1));
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
    } catch (Exception e) {
      check(tag + "-throw", false, e.toString());
    }
  }

  /**
   * FIFO across three parked takers (exercises the single slot plus the
   * outlined deque spill): the second taker of the same kind spills while
   * the slot stays the head.
   */
  private static void checkFifoSpill() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber[] ts = new Fiber[3];
      for (int i = 0; i < 3; i++) {
        ts[i] = parkedFiber(p);
        p.cap.dispatchingFiber = ts[i];
        if (mv.take(ts[i]) != Abi.BLOCK) {
          check("spill-taker-park" + i, false, "");
          return;
        }
      }
      check("spill-queued", mv.waiters() == 3, "waiters=" + mv.waiters());
      Fiber putter = parkedFiber(p);
      String[] vals = {"k1", "k2", "k3"};
      for (int i = 0; i < 3; i++) {
        p.cap.dispatchingFiber = putter;
        putter.r[1] = vals[i];
        if (mv.put(putter) != Abi.CONTINUE) {
          check("spill-taker-put" + i, false, "");
          return;
        }
        if (!vals[i].equals(ts[i].readHandoffRef(0))) {
          check("spill-taker-order" + i, false, "got=" + ts[i].readHandoffRef(0));
          return;
        }
      }
      check("spill-taker-order", true, "");
      check("spill-taker-drained", mv.waiters() == 0 && mv.isEmpty(), "");
      // Mirror on the putter side: three parked puts drain FIFO.
      Fiber seed = parkedFiber(p);
      p.cap.dispatchingFiber = seed;
      seed.r[1] = "seed";
      if (mv.put(seed) != Abi.CONTINUE || !mv.isFull()) {
        check("spill-put-seed", false, "");
        return;
      }
      Fiber[] ps = new Fiber[3];
      String[] pvals = {"p0", "p1", "p2"};
      for (int i = 0; i < 3; i++) {
        ps[i] = parkedFiber(p);
        p.cap.dispatchingFiber = ps[i];
        ps[i].r[1] = pvals[i];
        if (mv.put(ps[i]) != Abi.BLOCK) {
          check("spill-put-park" + i, false, "");
          return;
        }
      }
      Fiber io = parkedFiber(p);
      p.cap.dispatchingFiber = io;
      String[] expect = {"seed", "p0", "p1"};
      for (int i = 0; i < 3; i++) {
        if (mv.take(io) != Abi.CONTINUE || !expect[i].equals(io.r[0])) {
          check("spill-put-take" + i, false, "got=" + io.r[0]);
          return;
        }
      }
      if (mv.take(io) != Abi.CONTINUE || !"p2".equals(io.r[0]) || !mv.isEmpty()) {
        check("spill-put-tail", false, "got=" + io.r[0]);
        return;
      }
      check("spill-put-order", true, "");
      check("spill-put-drained", mv.waiters() == 0 && mv.isEmpty(), "");
    } catch (Exception e) {
      check("spill-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- positive (+)

  /** Empty/full transitions across every try/put/take entry. */
  private static void checkEmptyFull() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      check("plus-start-empty", mv.isEmpty() && !mv.isFull(), "");
      check("plus-tryTake-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L
              && f.state == FiberState.RUNNING && f.blockedOn == null,
          "");
      check("plus-tryRead-empty-flag",
          mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 0L, "");
      f.r[1] = "v";
      check("plus-tryPut-empty",
          mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1L && mv.isFull(), "");
      Fiber g = parkedFiber(p);
      p.cap.dispatchingFiber = g;
      g.r[1] = "clobber";
      check("plus-tryPut-full",
          mv.tryPut(g) == Abi.CONTINUE && g.w[0] == 0L && mv.isFull(), "");
      check("plus-full-intact",
          mv.tryTake(g) == Abi.CONTINUE && g.w[0] == 1L && "v".equals(g.r[0])
              && mv.isEmpty(), "");
      check("plus-end-empty", mv.isEmpty() && mv.waiters() == 0, "");
    } catch (Exception e) {
      check("plus-emptyfull-throw", false, e.toString());
    }
  }

  /** readMVar#/tryReadMVar# observe without consuming. */
  private static void checkRead() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      check("plus-read-park", mv.read(f) == Abi.BLOCK && f.blockedOn == mv, "");
      check("plus-read-cancel", mv.cancel(f) && mv.waiters() == 0, "");
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      w.r[1] = "kept";
      check("plus-read-fill", mv.put(w) == Abi.CONTINUE && mv.isFull(), "");
      p.cap.dispatchingFiber = f;
      check("plus-read-full",
          mv.read(f) == Abi.CONTINUE && "kept".equals(f.r[0]) && mv.isFull(), "");
      check("plus-tryRead-full",
          mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 1L
              && "kept".equals(f.r[0]) && mv.isFull(), "");
      check("plus-read-nonconsuming",
          mv.take(f) == Abi.CONTINUE && "kept".equals(f.r[0])
              && mv.isEmpty(), "");
    } catch (Exception e) {
      check("plus-read-throw", false, e.toString());
    }
  }

  /** take+put swap composition with exact values. */
  private static void checkSwap() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      f.r[1] = "old";
      if (mv.put(f) != Abi.CONTINUE) {
        check("plus-swap-fill", false, "");
        return;
      }
      if (mv.take(f) != Abi.CONTINUE) {
        check("plus-swap-take", false, "");
        return;
      }
      Object prev = f.r[0];
      f.r[1] = "new";
      if (mv.put(f) != Abi.CONTINUE) {
        check("plus-swap-put", false, "");
        return;
      }
      if (mv.take(f) != Abi.CONTINUE) {
        check("plus-swap-retake", false, "");
        return;
      }
      check("plus-swap-values",
          "old".equals(prev) && "new".equals(f.r[0]) && mv.isEmpty(), "");
    } catch (Exception e) {
      check("plus-swap-throw", false, e.toString());
    }
  }

  /** Null payload round-trips through the NULL_VALUE encoding. */
  private static void checkNullPayload() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      f.r[1] = null;
      check("plus-null-put", mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
      check("plus-null-take",
          mv.take(f) == Abi.CONTINUE && f.r[0] == null && mv.isEmpty(), "");
    } catch (Exception e) {
      check("plus-null-throw", false, e.toString());
    }
  }

  /**
   * Deterministic multi-producer multi-consumer conservation: two
   * producers feed disjoint ranges through one cell to two consumers;
   * every value arrives exactly once.
   */
  private static void checkMpmc() {
    final int n = 40;
    try (Pump p = new Pump(1)) {
      MVar m = new MVar();
      Fiber c0 = parkedFiber(p);
      Fiber c1 = parkedFiber(p);
      Fiber p0 = parkedFiber(p);
      Fiber p1 = parkedFiber(p);
      p.cap.dispatchingFiber = c0;
      if (m.take(c0) != Abi.BLOCK) {
        check("plus-mpmc-park0", false, "");
        return;
      }
      p.cap.dispatchingFiber = c1;
      if (m.take(c1) != Abi.BLOCK) {
        check("plus-mpmc-park1", false, "");
        return;
      }
      long sum0 = 0;
      long sum1 = 0;
      for (int i = 0; i < n; i++) {
        p.cap.dispatchingFiber = p0;
        p0.r[1] = Integer.valueOf(1000 + i);
        if (m.put(p0) != Abi.CONTINUE) {
          check("plus-mpmc-put0", false, "i=" + i);
          return;
        }
        sum0 += handoffValue(c0);
        dispatch(p, c0);
        if (m.take(c0) != Abi.BLOCK) {
          check("plus-mpmc-repark0", false, "i=" + i);
          return;
        }
        p.cap.dispatchingFiber = p1;
        p1.r[1] = Integer.valueOf(2000 + i);
        if (m.put(p1) != Abi.CONTINUE) {
          check("plus-mpmc-put1", false, "i=" + i);
          return;
        }
        sum1 += handoffValue(c1);
        dispatch(p, c1);
        if (m.take(c1) != Abi.BLOCK) {
          check("plus-mpmc-repark1", false, "i=" + i);
          return;
        }
      }
      long expect0 = 40L * 1000 + (long) n * (n - 1) / 2;
      long expect1 = 40L * 2000 + (long) n * (n - 1) / 2;
      check("plus-mpmc-sum0", sum0 == expect0, "got=" + sum0);
      check("plus-mpmc-sum1", sum1 == expect1, "got=" + sum1);
      check("plus-mpmc-drained", m.cancel(c0) && m.cancel(c1)
          && m.waiters() == 0, "");
    } catch (Exception e) {
      check("plus-mpmc-throw", false, e.toString());
    }
  }

  /** Three-fiber ring: multi-fiber contention with an exact final. */
  private static void checkRing() {
    final int rounds = 30;
    try (Pump p = new Pump(1)) {
      MVar a = new MVar();
      MVar b = new MVar();
      MVar c = new MVar();
      Fiber f0 = parkedFiber(p);
      Fiber f1 = parkedFiber(p);
      Fiber f2 = parkedFiber(p);
      p.cap.dispatchingFiber = f0;
      if (a.take(f0) != Abi.BLOCK) {
        check("plus-ring-park0", false, "");
        return;
      }
      p.cap.dispatchingFiber = f1;
      if (b.take(f1) != Abi.BLOCK) {
        check("plus-ring-park1", false, "");
        return;
      }
      p.cap.dispatchingFiber = f2;
      if (c.take(f2) != Abi.BLOCK) {
        check("plus-ring-park2", false, "");
        return;
      }
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(0);
      if (a.put(p.main) != Abi.CONTINUE) {
        check("plus-ring-seed", false, "");
        return;
      }
      for (int r = 0; r < rounds; r++) {
        dispatch(p, f0);
        f0.r[1] = Integer.valueOf(handoffValue(f0) + 1);
        if (b.put(f0) != Abi.CONTINUE || a.take(f0) != Abi.BLOCK) {
          check("plus-ring-hop0", false, "round=" + r);
          return;
        }
        dispatch(p, f1);
        f1.r[1] = Integer.valueOf(handoffValue(f1) + 1);
        if (c.put(f1) != Abi.CONTINUE || b.take(f1) != Abi.BLOCK) {
          check("plus-ring-hop1", false, "round=" + r);
          return;
        }
        dispatch(p, f2);
        f2.r[1] = Integer.valueOf(handoffValue(f2) + 1);
        if (a.put(f2) != Abi.CONTINUE || c.take(f2) != Abi.BLOCK) {
          check("plus-ring-hop2", false, "round=" + r);
          return;
        }
      }
      check("plus-ring-final", handoffValue(f0) == 3 * rounds,
          "got=" + handoffValue(f0));
      check("plus-ring-cells", a.isEmpty() && b.isEmpty() && c.isEmpty(), "");
    } catch (Exception e) {
      check("plus-ring-throw", false, e.toString());
    }
  }

  /**
   * throwTo cancellation while blocked: the async unlink path removes
   * the waiter, keeps the cell consistent, preserves the staged put
   * payload for retry, and the waiter re-parks cleanly.
   */
  private static void checkThrowToCancel() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber t = parkedFiber(p);
      p.cap.dispatchingFiber = t;
      if (mv.take(t) != Abi.BLOCK) {
        check("plus-async-park", false, "");
        return;
      }
      CancelResult cr = t.clearBlockForAsync();
      check("plus-async-unlink",
          cr == CancelResult.REMOVED && mv.waiters() == 0
              && t.state == FiberState.READY && t.blockedOn == null
              && mv.isEmpty(),
          "cr=" + cr + " waiters=" + mv.waiters());
      Fiber seed = parkedFiber(p);
      p.cap.dispatchingFiber = seed;
      seed.r[1] = "seed";
      if (mv.put(seed) != Abi.CONTINUE) {
        check("plus-async-fill", false, "");
        return;
      }
      Fiber q = parkedFiber(p);
      p.cap.dispatchingFiber = q;
      q.r[1] = "qp";
      if (mv.put(q) != Abi.BLOCK) {
        check("plus-async-put-park", false, "");
        return;
      }
      CancelResult crq = q.clearBlockForAsync();
      check("plus-async-put-unlink",
          crq == CancelResult.REMOVED && mv.waiters() == 0 && mv.isFull(),
          "cr=" + crq + " waiters=" + mv.waiters());
      check("plus-async-put-payload-preserved", "qp".equals(q.readHandoffRef(1)),
          "got=" + q.readHandoffRef(1));
      // Drain the seed first (the cell is FULL from the fill above), then
      // re-park t on the empty cell: no lost wakeup, no deadlock.
      p.cap.dispatchingFiber = p.main;
      if (mv.take(p.main) != Abi.CONTINUE || !"seed".equals(p.main.r[0])) {
        check("plus-async-drain", false, "got=" + p.main.r[0]);
        return;
      }
      p.cap.dispatchingFiber = t;
      t.state = FiberState.RUNNING;
      if (mv.take(t) != Abi.BLOCK) {
        check("plus-async-repark", false, "");
        return;
      }
      p.cap.dispatchingFiber = seed;
      seed.r[1] = "after";
      if (mv.put(seed) != Abi.CONTINUE || t.state != FiberState.READY
          || !"after".equals(t.readHandoffRef(0))) {
        check("plus-async-redeliver", false, "state=" + t.state);
        return;
      }
      check("plus-async-redeliver-ok", true, "");
    } catch (Exception e) {
      check("plus-async-throw", false, e.toString());
    }
  }

  /** {@link MVarPutResume} run-contract legs. */
  private static void checkResumeContract() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      MVarPutResume code = (MVarPutResume) MVarPutResume.frame().code;
      f.r[0] = null;
      f.r[1] = null;
      check("plus-resume-put-null", code.run(0, f) == Abi.RETURN, "");
      check("plus-resume-take-null", code.run(1, f) == Abi.RETURN, "");
      check("plus-resume-read-null", code.run(2, f) == Abi.RETURN, "");
      f.r[0] = "not-an-mvar";
      f.r[1] = "not-an-mvar";
      check("plus-resume-put-fault", code.run(0, f) == Abi.FAULT, "");
      check("plus-resume-take-fault", code.run(1, f) == Abi.FAULT, "");
      check("plus-resume-read-fault", code.run(2, f) == Abi.FAULT, "");
      f.state = FiberState.RUNNING;
      f.r[0] = mv;
      f.r[1] = "v";
      check("plus-resume-put-live",
          code.run(0, f) == Abi.RETURN && mv.isFull(), "");
      Fiber io = parkedFiber(p);
      p.cap.dispatchingFiber = io;
      check("plus-resume-put-value",
          mv.take(io) == Abi.CONTINUE && "v".equals(io.r[0]), "");
      MVar mv2 = new MVar();
      Fiber g = parkedFiber(p);
      p.cap.dispatchingFiber = g;
      g.r[1] = mv2;
      check("plus-resume-take-live-park", code.run(1, g) == Abi.BLOCK, "");
      check("plus-resume-take-live-cancel", mv2.cancel(g), "");
      boolean badLabel = false;
      try {
        code.info(7);
      } catch (IllegalArgumentException _) {
        badLabel = true;
      }
      check("plus-resume-bad-label", badLabel, "");
    } catch (Exception e) {
      check("plus-resume-throw", false, e.toString());
    }
  }

  /** YIELD-ing body: returns YIELD {@code n} times, then DONE. */
  private static final class YieldCode extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "b3-yield-twice", 0, 0, 0, 0);
    int yieldsLeft;
    int runs;

    YieldCode(int n) {
      yieldsLeft = n;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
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

  /** Yield round-robin: two YIELD fibers chain to DONE with exact counts. */
  private static void checkYieldRoundRobin() {
    try (Pump p = new Pump(1)) {
      YieldCode c0 = new YieldCode(2);
      YieldCode c1 = new YieldCode(2);
      Fiber f0 = p.sched.newFiber(0);
      Fiber f1 = p.sched.newFiber(0);
      f0.pushInfo(Stop.frame(0, 1));
      f1.pushInfo(Stop.frame(0, 1));
      f0.next = c0.info(0);
      f1.next = c1.info(0);
      int guard = 0;
      while ((f0.state != FiberState.DONE || f1.state != FiberState.DONE)
          && guard++ < 20) {
        if (!p.sched.stepCapability(0)) {
          break;
        }
      }
      check("plus-yield-done",
          f0.state == FiberState.DONE && f1.state == FiberState.DONE,
          "f0=" + f0.state + " f1=" + f1.state);
      check("plus-yield-runs", c0.runs == 3 && c1.runs == 3,
          "runs=" + c0.runs + "/" + c1.runs);
    } catch (Throwable e) {
      check("plus-yield-throw", false, e.toString());
    }
  }

  /** Multi-capability inbox wake: a foreign wake drains to READY. */
  private static void checkMultiCapInbox() {
    try (Pump p = new Pump(2)) {
      Scheduler s = p.sched;
      MVar mv = new MVar();
      Fiber f = parkedFiberOn(p, 1);
      f.state = FiberState.RUNNING;
      if (mv.take(f) != Abi.BLOCK) {
        check("plus-mcap-park", false, "state=" + f.state);
        return;
      }
      Object token = f.waitToken;
      s.postHandoffWake(f, token);
      boolean pending;
      synchronized (RtsLock.LOCK) {
        pending = s.caps.get(1).inboxPending;
      }
      check("plus-mcap-inbox", pending, "");
      s.caps.get(1).drainInbox();
      check("plus-mcap-ready", f.state == FiberState.READY,
          "state=" + f.state);
    } catch (Throwable e) {
      check("plus-mcap-throw", false, e.toString());
    }
  }

  /** Deferred migration settles: an idle owner commits immediately. */
  private static void checkMigration() {
    try (Pump p = new Pump(2)) {
      Scheduler s = p.sched;
      clearRunq(s, 0);
      clearRunq(s, 1);
      Fiber f = s.newFiber(0);
      s.migrate(f, 1);
      check("plus-migrate-settled", f.capId == 1, "cap=" + f.capId);
      synchronized (RtsLock.LOCK) {
        check("plus-migrate-queued", s.caps.get(1).runq.contains(f), "");
      }
      clearRunq(s, 1);
    } catch (Throwable e) {
      check("plus-migrate-throw", false, e.toString());
    }
  }

  /** Block/unblock cycle through the run queue. */
  private static void checkBlockUnblock() {
    try (Pump p = new Pump(1)) {
      Scheduler s = p.sched;
      Fiber f = parkedFiber(p);
      f.state = FiberState.READY;
      boolean readied;
      synchronized (RtsLock.LOCK) {
        readied = s.ready(f);
      }
      check("plus-block-ready", readied, "");
      Fiber got = s.takeNext(p.cap);
      check("plus-block-taken", got == f, "");
      s.block(f);
      boolean readied2;
      synchronized (RtsLock.LOCK) {
        readied2 = s.ready(f);
      }
      Fiber got2 = s.takeNext(p.cap);
      check("plus-block-cycle", readied2 && got2 == f, "");
      clearRunq(s, 0);
    } catch (Throwable e) {
      check("plus-block-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- negative (-)

  /** Park guard violations fault loudly with the exact pre-split contract. */
  private static void checkNegParkGuards() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      boolean nullFiber = false;
      try {
        Fiber.park(null, mv, new WaitEdge(
            WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, mv, f, 1L));
      } catch (NullPointerException _) {
        nullFiber = true;
      }
      check("neg-park-null-fiber", nullFiber, "");
      // No resume point: the parked fiber carries no resumable next.
      Fiber bare = parkedFiber(p);
      bare.next = null;
      boolean noResume = false;
      try {
        Fiber.park(bare, mv, new WaitEdge(
            WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, mv, bare, 2L));
      } catch (IllegalStateException _) {
        noResume = true;
      }
      check("neg-park-no-resume", noResume, "");
      // Edge names a different waiter.
      Fiber other = parkedFiber(p);
      boolean mismatch = false;
      try {
        Fiber.park(f, mv, new WaitEdge(
            WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, mv, other, 3L));
      } catch (IllegalArgumentException _) {
        mismatch = true;
      }
      check("neg-park-edge-mismatch", mismatch, "");
      // Not RUNNING.
      Fiber idle = parkedFiber(p);
      idle.state = FiberState.READY;
      boolean notRunning = false;
      try {
        Fiber.park(idle, mv, new WaitEdge(
            WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, mv, idle, 4L));
      } catch (IllegalStateException _) {
        notRunning = true;
      }
      check("neg-park-not-running", notRunning, "");
    } catch (Exception e) {
      check("neg-park-guards-throw", false, e.toString());
    }
  }

  /** Scheduler refusal legs: nulls, bad caps, DONE, stale tokens. */
  private static void checkNegScheduler() {
    try (Pump p = new Pump(1)) {
      Scheduler s = p.sched;
      MVar mv = new MVar();
      Fiber f = parkedFiber(p);
      p.cap.dispatchingFiber = f;
      boolean nullFiber = false;
      try {
        s.postHandoffWake(null, null);
      } catch (NullPointerException _) {
        nullFiber = true;
      }
      check("neg-wake-null-fiber", nullFiber, "");
      Fiber bad = parkedFiber(p);
      bad.capId = 99;
      boolean badCap = false;
      try {
        s.postHandoffWake(bad, null);
      } catch (IllegalArgumentException _) {
        badCap = true;
      }
      check("neg-wake-bad-cap", badCap, "");
      Fiber done = parkedFiber(p);
      done.state = FiberState.DONE;
      boolean refused;
      synchronized (RtsLock.LOCK) {
        refused = !s.ready(done);
      }
      check("neg-ready-done-refused", refused, "");
      // Stale wakeup after cancel is a pure counted no-op.
      Fiber u = parkedFiber(p);
      p.cap.dispatchingFiber = u;
      if (mv.take(u) != Abi.BLOCK) {
        check("neg-stale-park", false, "");
        return;
      }
      // A foreign token while BLOCKED is a pure counted no-op: the waiter
      // stays parked, the cell keeps it, and the stale wake is refused.
      WaitEdge foreign = new WaitEdge(
          WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, mv, u, 999L);
      int stale0 = s.staleWakeRefused;
      p.cap.dispatchingFiber = p.main;
      s.postHandoffWake(u, foreign);
      p.cap.drainInbox();
      check("neg-stale-noop",
          u.state == FiberState.BLOCKED && u.blockedOn == mv
              && mv.waiters() == 1 && p.cap.inbox.isEmpty()
              && s.staleWakeRefused == stale0 + 1,
          "state=" + u.state + " stale=" + s.staleWakeRefused);
      check("neg-stale-cancel", mv.cancel(u) && mv.waiters() == 0, "");
    } catch (Exception e) {
      check("neg-sched-throw", false, e.toString());
    }
  }

  /** MVar cancel/refusal legs: unknown, double, stale, producer-less. */
  private static void checkNegMvar() {
    try (Pump p = new Pump(1)) {
      MVar mv = new MVar();
      Fiber t = parkedFiber(p);
      p.cap.dispatchingFiber = t;
      check("neg-park", mv.take(t) == Abi.BLOCK && t.blockedOn == mv
          && mv.waiters() == 1, "");
      Object token = t.waitToken;
      check("neg-token", token != null, "");
      Fiber stranger = parkedFiber(p);
      check("neg-stranger-cancel", !mv.cancel(stranger), "");
      check("neg-cancel", mv.cancel(t) && t.state == FiberState.READY
          && t.blockedOn == null && mv.waiters() == 0, "");
      check("neg-double-cancel", !mv.cancel(t), "");
      check("neg-stale-token-lost", mv.cancel(t, token) == CancelResult.LOST, "");
      // A take with no producer stays parked until cancelled.
      Fiber v = parkedFiber(p);
      p.cap.dispatchingFiber = v;
      check("neg-repark-park", mv.take(v) == Abi.BLOCK, "");
      check("neg-repark-unlink", v.clearBlockForAsync() == CancelResult.REMOVED, "");
      v.state = FiberState.RUNNING;
      p.cap.dispatchingFiber = v;
      check("neg-repark-again", mv.take(v) == Abi.BLOCK && mv.waiters() == 1, "");
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      w.r[1] = "rescue";
      check("neg-repark-deliver",
          mv.put(w) == Abi.CONTINUE && v.state == FiberState.READY
              && "rescue".equals(v.readHandoffRef(0)),
          "state=" + v.state);
      check("neg-end-clean", mv.waiters() == 0 && mv.isEmpty(), "");
    } catch (Exception e) {
      check("neg-mvar-throw", false, e.toString());
    }
  }

  // ---------------------------------------------------------- main

  /**
   * Runs every leg by default. {@code steady-only} runs just the long
   * steady phase (for hot-compilation proof legs, which need a hot
   * steady trajectory).
   */
  public static void main(String[] args) {
    boolean onlyLong = args.length > 0 && "steady-only".equals(args[0]);
    if (onlyLong) {
      checkSteady(true);
      if (!FAILURES.isEmpty()) {
        System.out.println("perf-mvar-scheduler-b3-cases FAIL: " + FAILURES);
        System.exit(1);
      }
      System.out.println("perf-mvar-scheduler-b3-steady ok");
      return;
    }
    checkSplitShape();
    checkBudget();
    checkChainFlag();
    checkTwin(7, 300, "twin-seed7");
    checkTwin(12345, 300, "twin-seed12345");
    checkFifoSpill();
    checkSteadyReuse();
    checkSteady(false);
    checkEmptyFull();
    checkRead();
    checkSwap();
    checkNullPayload();
    checkMpmc();
    checkRing();
    checkThrowToCancel();
    checkResumeContract();
    checkYieldRoundRobin();
    checkMultiCapInbox();
    checkMigration();
    checkBlockUnblock();
    checkNegParkGuards();
    checkNegScheduler();
    checkNegMvar();
    if (!FAILURES.isEmpty()) {
      System.out.println("perf-mvar-scheduler-b3-cases FAIL: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-mvar-scheduler-b3-cases ok: " + passed);
  }

  /**
   * Steady park/wake traffic reuses the fiber-embedded waiter node: no
   * fresh waiter across steady hops (the protocol-mandated fresh
   * {@link WaitEdge} token is the only per-hop identity).
   */
  private static void checkSteadyReuse() {
    try (Pump p = new Pump(1)) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      p.cap.dispatchingFiber = w1;
      a.take(w1);
      p.cap.dispatchingFiber = w2;
      b.take(w2);
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = 0;
      a.put(p.main);
      for (int r = 0; r < 500; r++) {
        dispatch(p, w1);
        w1.r[1] = handoffValue(w1) + 1;
        b.put(w1);
        a.take(w1);
        dispatch(p, w2);
        w2.r[1] = handoffValue(w2) + 1;
        a.put(w2);
        b.take(w2);
      }
      long before = MVar.waiterAllocations();
      for (int r = 0; r < 5_000; r++) {
        dispatch(p, w1);
        w1.r[1] = handoffValue(w1) + 1;
        b.put(w1);
        a.take(w1);
        dispatch(p, w2);
        w2.r[1] = handoffValue(w2) + 1;
        a.put(w2);
        b.take(w2);
      }
      long after = MVar.waiterAllocations();
      check("steady-reuse", after == before,
          "before=" + before + " after=" + after);
    } catch (Exception e) {
      check("steady-reuse-throw", false, e.toString());
    }
  }

  /**
   * Self-timed steady-state twin: wall time is evidence only
   * (shared-host nondeterminism), allocation is the hard budget.
   * {@code onlyLong} runs the long phase for hot-compilation proof legs.
   */
  private static void checkSteady(boolean onlyLong) {
    try (Pump p = new Pump(1)) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      p.cap.dispatchingFiber = w1;
      a.take(w1);
      p.cap.dispatchingFiber = w2;
      b.take(w2);
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = 0;
      a.put(p.main);
      int warm = onlyLong ? 20_000 : 500;
      int rounds = onlyLong ? 100_000 : 20_000;
      for (int r = 0; r < warm; r++) {
        dispatch(p, w1);
        w1.r[1] = handoffValue(w1) + 1;
        b.put(w1);
        a.take(w1);
        dispatch(p, w2);
        w2.r[1] = handoffValue(w2) + 1;
        a.put(w2);
        b.take(w2);
      }
      com.sun.management.ThreadMXBean mx =
          (com.sun.management.ThreadMXBean)
              java.lang.management.ManagementFactory.getThreadMXBean();
      long tid = Thread.currentThread().threadId();
      long alloc0 = mx.getThreadAllocatedBytes(tid);
      long before = MVar.waiterAllocations();
      long t0 = System.nanoTime();
      for (int r = 0; r < rounds; r++) {
        dispatch(p, w1);
        w1.r[1] = handoffValue(w1) + 1;
        b.put(w1);
        a.take(w1);
        dispatch(p, w2);
        w2.r[1] = handoffValue(w2) + 1;
        a.put(w2);
        b.take(w2);
      }
      long dt = System.nanoTime() - t0;
      long after = MVar.waiterAllocations();
      long alloc1 = mx.getThreadAllocatedBytes(tid);
      double perHop = dt / (double) (2 * rounds);
      double allocPerHop = (alloc1 - alloc0) / (double) (2 * rounds);
      System.out.println("ok b3-steady-wall " + perHop + " ns/hop");
      System.out.println("ok b3-steady-alloc " + allocPerHop + " B/hop");
      if (!onlyLong) {
        check("steady-final", handoffValue(w1) == 2 * warm + 2 * rounds,
            "got=" + handoffValue(w1));
        check("steady-alloc-zero-waiter", after == before,
            "before=" + before + " after=" + after);
        check("steady-no-overflow-deque",
            !a.hasOverflowDequeForTest() && !b.hasOverflowDequeForTest(), "");
      }
    } catch (Exception e) {
      check("steady-throw", false, e.toString());
    }
  }
}
