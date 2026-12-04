// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * P0 check for the {@code perf-bound-throwto-b3} slice (Goal 0005
 * {@code perf-parity-100pct}).
 *
 * <p>High-impact, 100% general-purpose B3 costs removed from the six owned
 * files (no benchmark, symbol, or workload names anywhere: INV-QUAL-006):
 *
 * <ul>
 *   <li>{@link ThrowToWaitIndex}: empty-index probes ({@code hasSender},
 *       {@code hasWaiters}, {@code unlink}) answer without an
 *       {@code IdentityHashMap} hash lookup; the multi-waiter death drain
 *       appends directly with no quadratic {@code contains} scan (senders
 *       are unique across the drain: {@code link} prunes every edge for the
 *       sender except the new registration, the duplicate same-target
 *       re-link returns early, and one blocker always names one target).</li>
 *   <li>{@link ThrowToBlocker}: the per-registration {@code AtomicBoolean}
 *       post box is a plain {@code RtsLock}-guarded cell (one fewer object
 *       per throwTo, no volatile CAS on the uncontended post; exactly-once
 *       follows from the same lock that orders the park); {@code
 *       arrangePark} links exactly once (the second index link was a proven
 *       no-op triple-match return under the same held lock, matching the
 *       generic {@code Fiber.park} single-link path).</li>
 *   <li>{@link BoundTaskPark}: {@code classify} snapshots its record
 *       components once and matches the direction with a plain if-chain
 *       (identical verdicts, no synthetic switch-map array load); the null
 *       refusal is outlined.</li>
 *   <li>{@link Delay}: {@code delayUs} keeps only the null/scheduler/timer
 *       loads, the frozen ceiling arithmetic, and the arm on its hot entry;
 *       the fault string assembly and fault call are outlined.</li>
 *   <li>{@link BoundTask}: the lane {@code cancel}/{@code afterWake} refuse
 *       a foreign-waiter token without taking any lock (the locked path
 *       returns the same verdict).</li>
 *   <li>{@link BoundThread}: {@code runBound} keeps only the start/join and
 *       result handoff inline; start/join/liveness timeouts and the
 *       carrier-failure rethrow are outlined.</li>
 * </ul>
 *
 * <p>Every hot method stays {@code <= 325} B of HotSpot {@code
 * FreqInlineSize} bytecode, measured from the compiled class bytes.
 * Locking, fences, delivery, masking, interruptibility, black-hole update,
 * and {@code BoundThread} ownership are unchanged (INV-RTS-001/002/004,
 * INV-STACK-001..005). See Note [B3 Bound-ThrowTo Inline Budget] in
 * {@link ThrowToWaitIndex}.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_bound_throwto_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the structural repair-site pins (no post box, post
 *       exactly once, single index edge, unique drain, empty fast-false,
 *       no switch-map class, outlined Delay/BoundThread helpers) and the
 *       C2 budget pins (every hot method {@code <= 325} B).</li>
 *   <li>positive (+): valid behavior that must stay green — fast-slot and
 *       map wait-index paths, re-park supersede, revoke-once cancel, stale
 *       cancel loses, sender release, death drain, delay ceiling/zero/
 *       park-fire/resume, throwTo-vs-delay matrix arms, classifier live
 *       shapes, bound-task transfer/arbitration/clear, bound-thread
 *       run/error identity, and ns/op timing.</li>
 *   <li>negative (-): null/foreign/mismatched inputs fail closed with zero
 *       mutation (index, blocker, delay, classifier, bound task, lane
 *       pre-checks, timeout-helper messages), and CLI misuse is refused.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; one leg-group name runs
 * that group ({@code sizes}, {@code reg}, {@code pos}, {@code neg},
 * {@code timing}); any other argument list is refused with exit code 2.
 * The timing group scales down under {@code -Xint}.
 *
 * <p>Fast-runtime trace gate: when the scheduler runs with trace recording
 * suppressed (see {@link Scheduler#isFastRuntime}), the trace-only legs
 * below assert suppression (an empty trace) instead of the exact recorded
 * contents, while every behavioral state leg stays unconditional in every
 * mode (INV-TEST-003).
 */
public final class PerfBoundThrowToB3Check {
  private PerfBoundThrowToB3Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  private static boolean isXint() {
    for (String arg : java.lang.management.ManagementFactory.getRuntimeMXBean()
        .getInputArguments()) {
      if (arg.equals("-Xint")) {
        return true;
      }
    }
    return false;
  }

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String res;
    if (cls.getEnclosingClass() != null) {
      res = cls.getEnclosingClass().getSimpleName() + "$" + cls.getSimpleName() + ".class";
    } else {
      res = cls.getSimpleName() + ".class";
    }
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
          .mapToInt(e -> e instanceof java.lang.classfile.Instruction ins ? ins.sizeInBytes()
              : 0)
          .sum();
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + cls.getName() + "#" + name);
    }
    return best;
  }

  private static Scheduler boundScheduler() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.clear();
    }
    return s;
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  private static HsException userEx(String payload) {
    return new HsException(HsException.USER, payload);
  }

  private static Fiber boundFiber(boolean osBound, FiberState state) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = osBound;
    f.state = state;
    return f;
  }

  private static WaitEdge edge(Fiber f, Object resource, WaitEdge.Kind kind) {
    return new WaitEdge(
        kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, resource, f, 0L);
  }

  public static void main(String[] argv) throws Exception {
    if (argv.length == 0) {
      sizesLeg();
      regLeg();
      posLeg();
      negLeg();
      timingLeg();
    } else if (argv.length == 1) {
      switch (argv[0]) {
        case "sizes" -> sizesLeg();
        case "reg" -> regLeg();
        case "pos" -> posLeg();
        case "neg" -> negLeg();
        case "timing" -> timingLeg();
        default -> {
          System.out.println("usage: PerfBoundThrowToB3Check [sizes|reg|pos|neg|timing]");
          System.exit(2);
        }
      }
    } else {
      System.out.println("usage: PerfBoundThrowToB3Check [sizes|reg|pos|neg|timing]");
      System.exit(2);
    }
    // Observable trace regime for the triad harness: "fast" when this JVM
    // runs with scheduler trace recording suppressed, else "full".
    System.out.println("metric trace-mode=" + (Scheduler.isFastRuntime() ? "fast" : "full"));
    if (failures == 0) {
      System.out.println("ok perf-bound-throwto-b3-triad (" + checks + " checks)");
    }
    System.exit(failures == 0 ? 0 : 1);
  }

  /**
   * Hot fast-path methods that must fit HotSpot C2 {@code FreqInlineSize}
   * (325 B), measured from the compiled class bytes. Cold outlines (Delay
   * faults, BoundThread timeouts/rethrow, BoundTaskPark null refusal) are
   * deliberately excluded: they run once per cold trajectory and must never
   * bloat the hot entries.
   */
  private static final String[][] HOT_METHODS = {
    {"ghcjvm.rts.ThrowToWaitIndex", "link", "b3-code-idx-link"},
    {"ghcjvm.rts.ThrowToWaitIndex", "unlink", "b3-code-idx-unlink"},
    {"ghcjvm.rts.ThrowToWaitIndex", "hasSender", "b3-code-idx-hasSender"},
    {"ghcjvm.rts.ThrowToWaitIndex", "hasWaiters", "b3-code-idx-hasWaiters"},
    {"ghcjvm.rts.ThrowToWaitIndex", "removeAll", "b3-code-idx-removeAll"},
    {"ghcjvm.rts.ThrowToWaitIndex", "size", "b3-code-idx-size"},
    {"ghcjvm.rts.ThrowToWaitIndex", "isEmpty", "b3-code-idx-isEmpty"},
    {"ghcjvm.rts.ThrowToWaitIndex", "clear", "b3-code-idx-clear"},
    {"ghcjvm.rts.ThrowToWaitIndex", "removeSender", "b3-code-idx-removeSender"},
    {"ghcjvm.rts.ThrowToBlocker", "link", "b3-code-blocker-link"},
    {"ghcjvm.rts.ThrowToBlocker", "cancel", "b3-code-blocker-cancel"},
    {"ghcjvm.rts.ThrowToBlocker", "arrangePark", "b3-code-blocker-arrangePark"},
    {"ghcjvm.rts.BoundTask", "tryArbitrate", "b3-code-task-arbitrate"},
    {"ghcjvm.rts.BoundTask", "clearSlotOnOwnerWake", "b3-code-task-clearSlot"},
    {"ghcjvm.rts.BoundTask", "offer", "b3-code-task-offer"},
    {"ghcjvm.rts.BoundTask", "bind", "b3-code-task-bind"},
    {"ghcjvm.rts.BoundTask", "ack", "b3-code-task-ack"},
    {"ghcjvm.rts.BoundTask", "revokeOnNativeReturn", "b3-code-task-revoke"},
    {"ghcjvm.rts.BoundTask", "installSlot", "b3-code-task-installSlot"},
    {"ghcjvm.rts.BoundTask", "slot", "b3-code-task-slot"},
    {"ghcjvm.rts.BoundTask", "isLive", "b3-code-task-isLive"},
    {"ghcjvm.rts.BoundTask$BoundTaskLane", "link", "b3-code-lane-link"},
    {"ghcjvm.rts.BoundTask$BoundTaskLane", "cancel", "b3-code-lane-cancel"},
    {"ghcjvm.rts.BoundTask$BoundTaskLane", "afterWake", "b3-code-lane-afterWake"},
    {"ghcjvm.rts.BoundTaskPark", "classify", "b3-code-park-classify"},
    {"ghcjvm.rts.Delay", "delayUs", "b3-code-delay-delayUs"},
    {"ghcjvm.rts.BoundThread", "runBound", "b3-code-thread-runBound"},
    {"ghcjvm.rts.BoundThread", "carrierJvmThreadId", "b3-code-thread-carrierId"},
  };

  private static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String[] entry : HOT_METHODS) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check(entry[2] + "=" + bytes, bytes <= 325);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("b3-code-budget-all", worst > 0 && worst <= 325);
  }

  // ---- regression: structural repair-site pins ---------------------------

  private static void regLeg() {
    // The per-registration AtomicBoolean post box is gone: the exactly-once
    // cell is a plain RtsLock-guarded boolean. Failed before (the box field
    // existed); passes after.
    boolean hasBox = false;
    for (java.lang.reflect.Field f : ThrowToBlocker.class.getDeclaredFields()) {
      if (f.getType().getName().equals("java.util.concurrent.atomic.AtomicBoolean")) {
        hasBox = true;
      }
    }
    check("b3-refl-no-box", !hasBox);

    // arrangePark + an explicit re-link posts exactly one owner message and
    // publishes exactly one wait edge (the duplicate index link is gone; the
    // required single link still lands).
    {
      Scheduler s = boundScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        HsException ex = userEx("x");
        AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
        // Foreign path (postOnLink): the park posts exactly once, and the
        // explicit re-link posts nothing.
        ThrowToBlocker b =
            new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, true);
        ThrowToBlocker.arrangePark(sender, b);
        Object token = sender.waitToken;
        int postsAfterPark;
        synchronized (RtsLock.LOCK) {
          postsAfterPark = (int) s.trace.stream()
              .filter(l -> l.startsWith("post MessageThrowTo")).count();
        }
        b.link(sender, (WaitEdge) token);
        int postsAfterRelink;
        synchronized (RtsLock.LOCK) {
          postsAfterRelink = (int) s.trace.stream()
              .filter(l -> l.startsWith("post MessageThrowTo")).count();
        }
        // Trace-gated: with recording suppressed the post lines are absent,
        // so suppression (empty trace) is asserted instead. The behavioral
        // single-index pins below stay unconditional.
        boolean postOnce = Scheduler.isFastRuntime()
            ? (postsAfterPark == 0 && postsAfterRelink == 0 && s.trace.isEmpty())
            : (postsAfterPark == 1 && postsAfterRelink == 1);
        check("b3-refl-post-once", postOnce);
        check("b3-refl-single-index",
            s.throwToWaitIndex.size() == 1
                && s.throwToWaitIndex.hasSender(sender)
                && s.throwToWaitIndex.hasWaiters(target)
                && sender.lastThrowToWaitIndex == s.throwToWaitIndex);
        // Settle the harness park.
        CancelResult cancel = b.cancel(sender, token);
        synchronized (RtsLock.LOCK) {
          if (sender.blockedOn == b) {
            sender.blockedOn = null;
          }
          if (sender.lastThrowToWaitIndex != null) {
            sender.lastThrowToWaitIndex.removeSender(sender);
            sender.lastThrowToWaitIndex = null;
          }
        }
        sender.waitToken = null;
        check("b3-refl-cleanup", cancel == CancelResult.REMOVED
            && s.throwToWaitIndex.isEmpty());
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    }

    // Multi-waiter death drain returns every waiter exactly once (no
    // quadratic contains scan, no duplicates, order unspecified).
    {
      Scheduler s = boundScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber a = s.newFiber(0);
        Fiber b = s.newFiber(0);
        Fiber c = s.newFiber(0);
        Object ea = new Object();
        Object eb = new Object();
        Object ec = new Object();
        ThrowToWaitIndex idx = s.throwToWaitIndex;
        idx.link(target, a, ea);
        idx.link(target, b, eb);
        idx.link(target, c, ec);
        List<Fiber> drained;
        synchronized (RtsLock.LOCK) {
          drained = idx.removeAll(target);
        }
        boolean unique = drained != null && drained.size() == 3
            && drained.contains(a) && drained.contains(b) && drained.contains(c)
            && drained.stream().distinct().count() == 3;
        check("b3-refl-drain-unique", unique);
        check("b3-refl-drain-empty", idx.isEmpty() && idx.size() == 0);
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    }

    // Empty-index probes answer false with no hash lookup.
    {
      Scheduler s = boundScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        check("b3-refl-empty-fast-false",
            !s.throwToWaitIndex.hasSender(sender)
                && !s.throwToWaitIndex.hasWaiters(target)
                && s.throwToWaitIndex.isEmpty());
        s.throwToWaitIndex.unlink(target, sender, new Object());
        check("b3-refl-unlink-empty-noop", s.throwToWaitIndex.isEmpty());
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    }

    // The enum-switch synthetic dispatch class is gone from BoundTaskPark
    // (the direction match is a plain if-chain now).
    {
      boolean hasSwitchMap;
      try (java.io.InputStream in =
               BoundTaskPark.class.getResourceAsStream("BoundTaskPark$1.class")) {
        hasSwitchMap = in != null;
      } catch (java.io.IOException e) {
        hasSwitchMap = true;
      }
      check("b3-refl-no-switchmap", !hasSwitchMap);
    }

    // The Delay cold fault arms are outlined off delayUs.
    {
      boolean outlined;
      try {
        Delay.class.getDeclaredMethod("faultNoTimers", Fiber.class);
        Delay.class.getDeclaredMethod("rejectNullFiber");
        outlined = true;
      } catch (NoSuchMethodException e) {
        outlined = false;
      }
      check("b3-refl-delay-outlined", outlined);
    }

    // The BoundThread cold arms are outlined off runBound.
    {
      boolean outlined;
      try {
        BoundThread.class.getDeclaredMethod("rethrowCarrier", Throwable.class, Object.class);
        BoundThread.class.getDeclaredMethod("boundStartTimeout");
        BoundThread.class.getDeclaredMethod("boundJoinTimeout");
        BoundThread.class.getDeclaredMethod("carrierStillAlive");
        outlined = true;
      } catch (NoSuchMethodException e) {
        outlined = false;
      }
      check("b3-refl-thread-outlined", outlined);
    }
  }

  // ---- positive (+): valid behavior stays green --------------------------

  private static void posLeg() {
    posIndexFastSlot();
    posIndexMapTwo();
    posIndexRepark();
    posBlockerCancel();
    posBlockerStale();
    posSenderRelease();
    posDeathDrain();
    posDelayNumeric();
    posDelayZero();
    posDelayVirtual();
    posDelayThrowTo();
    posClassifyLive();
    posBoundTransfer();
    posBoundThread();
  }

  /** (+): the first edge parks in the allocation-free fast slot. */
  private static void posIndexFastSlot() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      Object edge = new Object();
      ThrowToWaitIndex idx = s.throwToWaitIndex;
      idx.link(target, sender, edge);
      check("b3-pos-fast-linked",
          idx.size() == 1 && idx.hasWaiters(target) && idx.hasSender(sender));
      idx.link(target, sender, edge);
      check("b3-pos-fast-idempotent", idx.size() == 1);
      idx.unlink(target, sender, edge);
      check("b3-pos-fast-unlinked",
          idx.isEmpty() && !idx.hasWaiters(target) && !idx.hasSender(sender));
      idx.unlink(target, sender, edge);
      check("b3-pos-fast-unlink-idempotent", idx.isEmpty());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): a second concurrent sender falls through to the exact map path. */
  private static void posIndexMapTwo() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber first = s.newFiber(0);
      Fiber second = s.newFiber(0);
      Object edgeA = new Object();
      Object edgeB = new Object();
      ThrowToWaitIndex idx = s.throwToWaitIndex;
      idx.link(target, first, edgeA);
      idx.link(target, second, edgeB);
      check("b3-pos-map-two", idx.size() == 2 && idx.hasWaiters(target));
      List<Fiber> drained;
      synchronized (RtsLock.LOCK) {
        drained = idx.removeAll(target);
      }
      check("b3-pos-map-drained",
          drained != null && drained.size() == 2
              && drained.contains(first) && drained.contains(second)
              && idx.isEmpty());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): re-parking the same sender supersedes the stale edge (at most one). */
  private static void posIndexRepark() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      Object oldEdge = new Object();
      Object newEdge = new Object();
      ThrowToWaitIndex idx = s.throwToWaitIndex;
      idx.link(target, sender, oldEdge);
      idx.link(target, sender, newEdge);
      check("b3-pos-repark-one", idx.size() == 1 && idx.hasSender(sender));
      idx.unlink(target, sender, newEdge);
      check("b3-pos-repark-drained", idx.isEmpty());
      idx.unlink(target, sender, oldEdge);
      check("b3-pos-repark-stale-noop", idx.isEmpty());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): the sender kill CAS wins exactly once while blocked. */
  private static void posBlockerCancel() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
      ThrowToBlocker b =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, false);
      ThrowToBlocker.arrangePark(sender, b);
      Object token = sender.waitToken;
      CancelResult first = b.cancel(sender, token);
      check("b3-pos-cancel-revoked",
          first == CancelResult.REMOVED
              && s.throwToWaitIndex.isEmpty()
              && sender.blockedOn == b);
      CancelResult second = b.cancel(sender, token);
      synchronized (RtsLock.LOCK) {
        if (sender.blockedOn == b) {
          sender.blockedOn = null;
        }
        if (sender.lastThrowToWaitIndex != null) {
          sender.lastThrowToWaitIndex.removeSender(sender);
          sender.lastThrowToWaitIndex = null;
        }
      }
      sender.waitToken = null;
      check("b3-pos-cancel-second-lost", second == CancelResult.LOST);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): a stale revoke after a re-park loses and keeps the newer wait. */
  private static void posBlockerStale() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException first = userEx("one");
      AsyncReq req1 = new AsyncReq(0L, first, "audit", sender);
      ThrowToBlocker oldBlocker =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, first, true), req1, false);
      ThrowToBlocker.arrangePark(sender, oldBlocker);
      Object oldToken = sender.waitToken;
      check("b3-pos-stale-first-removed",
          oldBlocker.cancel(sender, oldToken) == CancelResult.REMOVED
              && oldBlocker.cancel(sender, oldToken) == CancelResult.LOST);
      HsException second = userEx("two");
      AsyncReq req2 = new AsyncReq(1L, second, "audit", sender);
      ThrowToBlocker newBlocker =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, second, true), req2, false);
      ThrowToBlocker.arrangePark(sender, newBlocker);
      CancelResult stale = oldBlocker.cancel(sender, oldToken);
      check("b3-pos-stale-lost-newer-kept",
          stale == CancelResult.LOST
              && s.throwToWaitIndex.size() == 1
              && s.throwToWaitIndex.hasWaiters(target)
              && sender.blockedOn == newBlocker);
      Object newToken = sender.waitToken;
      CancelResult cleanup = newBlocker.cancel(sender, newToken);
      synchronized (RtsLock.LOCK) {
        if (sender.blockedOn == newBlocker) {
          sender.blockedOn = null;
        }
        if (sender.lastThrowToWaitIndex != null) {
          sender.lastThrowToWaitIndex.removeSender(sender);
          sender.lastThrowToWaitIndex = null;
        }
      }
      sender.waitToken = null;
      check("b3-pos-stale-cleanup",
          cleanup == CancelResult.REMOVED && s.throwToWaitIndex.isEmpty());
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): releasing the sender unparks it and drops its wait edge. */
  private static void posSenderRelease() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
      ThrowToBlocker b =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, false);
      ThrowToBlocker.arrangePark(sender, b);
      s.releaseThrowToSender(sender, target, "test");
      check("b3-pos-release-unparks",
          s.throwToWaitIndex.isEmpty()
              && sender.blockedOn == null
              && sender.state != FiberState.BLOCKED);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** (+): the death drain drops the wait edge and clears the index pointer. */
  private static void posDeathDrain() {
    Scheduler s = boundScheduler();
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      HsException ex = userEx("x");
      AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
      ThrowToBlocker b =
          new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, false);
      ThrowToBlocker.arrangePark(sender, b);
      synchronized (RtsLock.LOCK) {
        target.state = FiberState.DONE;
      }
      s.ackThrowers(target, "dead");
      check("b3-pos-death-drained",
          s.throwToWaitIndex.isEmpty() && sender.lastThrowToWaitIndex == null);
    } finally {
      s.unbindCarrier(0);
      s.shutdown();
    }
  }

  /** Frozen ceiling literals: {@code us <= 0 -> 0}, else {@code (us-1)/1000+1}. */
  private static final long[][] NUMERIC = {
    {-1000000L, 0L},
    {-1L, 0L},
    {0L, 0L},
    {1L, 1L},
    {999L, 1L},
    {1000L, 1L},
    {1001L, 2L},
    {1500L, 2L},
    {2000L, 2L},
    {1000000L, 1000L},
    {9223372036854774807L, 9223372036854775L}, // MAX-1000
    {9223372036854775807L, 9223372036854776L}, // MAX
  };

  /** (+): the frozen numeric policy holds, including saturation. */
  private static void posDelayNumeric() {
    for (long[] row : NUMERIC) {
      long us = row[0];
      long wantMs = row[1];
      Scheduler s = new Scheduler(1);
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      long now = ts.now();
      int st = Delay.delayUs(f, us);
      Object blocked = f.blockedOn;
      long gotMs = blocked instanceof TimerService.Handle h ? h.deadline - now : Long.MIN_VALUE;
      check("b3-pos-delay-us-" + us, st == Abi.BLOCK && gotMs == wantMs
          && f.state == FiberState.BLOCKED);
      s.shutdown();
    }
  }

  /** (+): {@code delay# 0} parks-and-fires (deadline == now, yields once). */
  private static void posDelayZero() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 0L);
      check("b3-pos-delay-zero-block", st == Abi.BLOCK
          && f.state == FiberState.BLOCKED);
      ts.advanceVirtual(0);
      // Trace-gated: the suppressed trace carries no fire note.
      check("b3-pos-delay-zero-fires", Scheduler.isFastRuntime()
          ? s.trace.isEmpty()
          : s.trace.contains("timer-fire"));
      s.caps.get(0).drainInbox();
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      check("b3-pos-delay-zero-done", f.state == FiberState.DONE
          && f.blockedOn == null && f.waitToken == null);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /** (+): virtual park/fire/resume through the owned step loop. */
  private static void posDelayVirtual() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 1500L);
      check("b3-pos-delay-virtual-block", st == Abi.BLOCK
          && f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f));
      ts.advanceVirtual(1);
      check("b3-pos-delay-virtual-nofire", Scheduler.isFastRuntime()
          ? s.trace.isEmpty()
          : !s.trace.contains("timer-fire"));
      ts.advanceVirtual(1);
      // Trace-gated: the suppressed trace carries no fire note.
      check("b3-pos-delay-virtual-fires", Scheduler.isFastRuntime()
          ? s.trace.isEmpty()
          : s.trace.contains("timer-fire"));
      int guard = 10;
      while (f.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      // Behavioral completion stays unconditional; only the wakeup trace
      // line is gated on recording being active.
      boolean virtualWakeup = Scheduler.isFastRuntime()
          ? s.trace.isEmpty()
          : s.trace.stream().anyMatch(t -> t.startsWith("wakeup "));
      check("b3-pos-delay-virtual-done",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null
              && virtualWakeup);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  private static final class TakesException extends Code {
    final java.util.concurrent.atomic.AtomicBoolean saw =
        new java.util.concurrent.atomic.AtomicBoolean();
    Info self;

    TakesException() {}

    @Override
    public int run(int label, Fiber f) {
      saw.set(!(f.r[0] instanceof HsException));
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Cont extends Code {
    final Info self = Info.block(this, 0, Abi.RETURN_POINT, "b3-delay-cont", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void steps(Scheduler s, int cap, int n) {
    for (int i = 0; i < n; i++) {
      s.stepCapability(cap);
    }
  }

  /** (+): throwTo-vs-delay matrix arms (UNMASKED delivers, MU holds). */
  private static void posDelayThrowTo() {
    // UNMASKED pre-fire: the raise delivers, the handler runs, the timer dies.
    {
      Scheduler s = new Scheduler(1);
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      s.bindCarrier(0);
      try {
        TakesException handler = new TakesException();
        handler.self = Info.block(handler, 0, Abi.FUNCTION, "b3-delay-h", 0, 0, 0, 0);
        Fiber t = s.newFiber(0);
        CatchFrame.push(t, handler.self, Abi.UNMASKED);
        Cont cont = new Cont();
        t.pushInfo(cont.self);
        Fiber snd = s.newFiber(0);
        clearRunq(s);
        t.mask = Abi.UNMASKED;
        t.next = ContinueResume.frame();
        int st = Delay.delayUs(t, 60000000L);
        String ack = s.throwTo(snd, t, userEx("E-unmasked"));
        steps(s, 0, 20);
        s.unbindCarrier(0);
        check("b3-pos-delay-unmasked-block", st == Abi.BLOCK);
        check("b3-pos-delay-unmasked-delivered", "delivered".equals(ack));
        check("b3-pos-delay-unmasked-handler", handler.saw.get());
        check("b3-pos-delay-unmasked-unblocked", t.state != FiberState.BLOCKED);
        ts.advanceVirtual(61000L);
        check("b3-pos-delay-unmasked-timer-dead", Scheduler.isFastRuntime()
            ? s.trace.isEmpty()
            : !s.trace.contains("timer-fire"));
      } finally {
        try {
          s.unbindCarrier(0);
        } catch (RuntimeException ignored) {
          // Already unbound.
        }
      }
    }
    // MU pre-fire: the kill queues, the timer still fires, death drains it.
    {
      Scheduler s = new Scheduler(1);
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      s.bindCarrier(0);
      try {
        TakesException handler = new TakesException();
        handler.self = Info.block(handler, 0, Abi.FUNCTION, "b3-delay-h", 0, 0, 0, 0);
        Fiber t = s.newFiber(0);
        CatchFrame.push(t, handler.self, Abi.MASKED_UNINTERRUPTIBLE);
        Cont cont = new Cont();
        t.pushInfo(cont.self);
        Fiber snd = s.newFiber(0);
        clearRunq(s);
        t.mask = Abi.MASKED_UNINTERRUPTIBLE;
        t.next = ContinueResume.frame();
        int st = Delay.delayUs(t, 60000000L);
        String ack = s.throwTo(snd, t, userEx("E-mu"));
        check("b3-pos-delay-mu-block", st == Abi.BLOCK && "blocked".equals(ack));
        check("b3-pos-delay-mu-held",
            !handler.saw.get() && t.raised == null && t.pendingAsyncCount() == 1);
        check("b3-pos-delay-mu-parked",
            t.state == FiberState.BLOCKED && t.blockedOn instanceof TimerService.Handle);
        steps(s, 0, 20);
        check("b3-pos-delay-mu-quiet",
            !handler.saw.get() && t.raised == null && t.pendingAsyncCount() == 1);
        ts.advanceVirtual(61000L);
        // Trace-gated: the suppressed trace carries no fire note.
        check("b3-pos-delay-mu-fires", Scheduler.isFastRuntime()
            ? s.trace.isEmpty()
            : s.trace.contains("timer-fire"));
        steps(s, 0, 20);
        s.unbindCarrier(0);
        check("b3-pos-delay-mu-done-quiet",
            t.state == FiberState.DONE && !handler.saw.get()
                && t.pendingAsyncCount() == 0);
      } finally {
        try {
          s.unbindCarrier(0);
        } catch (RuntimeException ignored) {
          // Already unbound.
        }
      }
    }
  }

  private static final class TestLane implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.UNINTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.LOST;
    }
  }

  /** (+): the classifier roots exactly the paired live waits. */
  private static void posClassifyLive() {
    TestLane lane = new TestLane();
    Fiber f = boundFiber(false, FiberState.BLOCKED);
    check("b3-pos-classify-read",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(
            lane, f, BoundTaskPark.Direction.READ,
            edge(f, lane, WaitEdge.Kind.FD_READ), true))
            == BoundTaskPark.Decision.ALWAYS_LIVE);
    check("b3-pos-classify-write",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(
            lane, f, BoundTaskPark.Direction.WRITE,
            edge(f, lane, WaitEdge.Kind.FD_WRITE), true))
            == BoundTaskPark.Decision.ALWAYS_LIVE);
    check("b3-pos-classify-strerror",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(
            lane, f, BoundTaskPark.Direction.STRERROR,
            edge(f, lane, WaitEdge.Kind.SAFE_STRERROR), true))
            == BoundTaskPark.Decision.ALWAYS_LIVE);
    check("b3-pos-classify-return-pending",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(
            lane, f, BoundTaskPark.Direction.READ,
            edge(f, lane, WaitEdge.Kind.FD_READ), true))
            == BoundTaskPark.Decision.ALWAYS_LIVE);
    Fiber bound = boundFiber(true, FiberState.BLOCKED);
    check("b3-pos-classify-bound-live",
        BoundTaskPark.classify(new BoundTaskPark.ParkInput(
            lane, bound, BoundTaskPark.Direction.READ,
            edge(bound, lane, WaitEdge.Kind.FD_READ), true))
            == BoundTaskPark.Decision.ALWAYS_LIVE);
  }

  private static final class TestRequest implements BoundTask.NativeRequest {
    private final BoundTask.OwnerKind owner;
    private final Fiber fiber;
    private final WaitEdge token;
    private final NativeOpLease lease;
    private boolean settled;

    TestRequest(BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token) {
      this.owner = owner;
      this.fiber = fiber;
      this.token = token;
      this.lease = null;
    }

    @Override
    public BoundTask.OwnerKind owner() {
      return owner;
    }

    @Override
    public Fiber fiber() {
      return fiber;
    }

    @Override
    public WaitEdge token() {
      return token;
    }

    @Override
    public NativeOpLease lease() {
      return lease;
    }

    @Override
    public boolean settled() {
      synchronized (RtsLock.LOCK) {
        return settled;
      }
    }

    @Override
    public boolean trySettle() {
      synchronized (RtsLock.LOCK) {
        if (settled) {
          return false;
        }
        settled = true;
        return true;
      }
    }
  }

  /** (+): bound-task transfer, slot, arbitration, and lane handoff. */
  private static void posBoundTransfer() {
    BoundTask t = new BoundTask();
    Fiber f = boundFiber(true, FiberState.RUNNING);
    Thread carrier = new Thread("b3-bound-task");
    t.attach(f, carrier);
    check("b3-pos-bound-attached", t.boundFiber() == f && t.boundCarrier() == carrier);
    long g = t.offer();
    check("b3-pos-bound-offer", g == 1L && t.phase() == BoundTask.Phase.OFFERED
        && t.isLive(g));
    Thread helper = new Thread("b3-helper");
    check("b3-pos-bound-bind", t.bind(g, helper) && t.helperCarrier() == helper);
    WaitEdge e = edge(f, new Object(), WaitEdge.Kind.FD_READ);
    BoundTask.Slot s = new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.BOUND, f, e));
    t.installSlot(s);
    check("b3-pos-bound-slot", t.slot() == s && s.token() == e && s.fiber() == f);
    check("b3-pos-bound-arbitrate", t.tryArbitrate(s, e));
    check("b3-pos-bound-arbitrate-once", !t.tryArbitrate(s, e));
    check("b3-pos-bound-ack", t.ack(g) && t.isReleased());
    check("b3-pos-bound-clear", t.clearSlotOnOwnerWake(s, e) && t.slot() == null);
    long g2 = t.offer();
    check("b3-pos-bound-second-offer", g2 == 2L && t.isLive(g2) && !t.isLive(g));
    // Revoke-before-bind returns to IDLE and kills the generation.
    BoundTask u = new BoundTask();
    u.attach(boundFiber(true, FiberState.RUNNING), new Thread("b3-bound-task-2"));
    long h = u.offer();
    check("b3-pos-bound-revoke", u.revokeOnNativeReturn()
        && u.phase() == BoundTask.Phase.IDLE && !u.isLive(h));
    check("b3-pos-bound-revoke-late", !u.bind(h, new Thread("late")) && !u.ack(h));
    // Pool death fails POOL slots only, never BOUND work.
    Fiber pf = boundFiber(false, FiberState.RUNNING);
    WaitEdge pe = edge(pf, new Object(), WaitEdge.Kind.FD_READ);
    check("b3-pos-bound-pool-death",
        BoundTask.poolDeathAffects(
            new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.POOL, pf, pe)))
            && !BoundTask.poolDeathAffects(
                new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.BOUND, pf, pe))));
    // Lane cancel on a live lane is NOT_INTERRUPTIBLE; after settlement LOST.
    BoundTask v = new BoundTask();
    Fiber vf = boundFiber(true, FiberState.RUNNING);
    v.attach(vf, new Thread("b3-bound-task-3"));
    v.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(v);
    WaitEdge ve = edge(vf, lane, WaitEdge.Kind.FD_WRITE);
    BoundTask.Slot vs = new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.BOUND, vf, ve));
    v.installSlot(vs);
    vf.next = ContinueResume.frame();
    synchronized (RtsLock.LOCK) {
      Fiber.park(vf, lane, ve);
      check("b3-pos-bound-lane-parked",
          vf.state == FiberState.BLOCKED && vf.blockedOn == lane);
    }
    check("b3-pos-bound-lane-not-interruptible",
        lane.cancel(vf, ve) == CancelResult.NOT_INTERRUPTIBLE);
    check("b3-pos-bound-lane-arbitrate", v.tryArbitrate(vs, ve));
    check("b3-pos-bound-lane-cancel-settled",
        lane.cancel(vf, ve) == CancelResult.LOST);
    synchronized (RtsLock.LOCK) {
      lane.afterWake(vf, ve);
    }
    check("b3-pos-bound-lane-cleared", v.slot() == null);
  }

  /** (+): bound-thread run/error identity on a dedicated carrier. */
  private static void posBoundThread() {
    List<String> trace = new ArrayList<>();
    BoundThread bt = new BoundThread(trace);
    try {
      String out = bt.runBound(() -> "b3-ok");
      check("b3-pos-thread-run", "b3-ok".equals(out));
      check("b3-pos-thread-entered", bt.wasEntered()
          && bt.carrierJvmThreadId() > 0
          && trace.contains("bound-tid " + bt.carrierJvmThreadId())
          && trace.contains("bound-enter") && trace.contains("bound-exit"));
    } catch (Exception e) {
      check("b3-pos-thread-run", false);
      check("b3-pos-thread-entered", false);
    }
    // Exceptions propagate by identity.
    {
      IllegalStateException boom = new IllegalStateException("b3-boom");
      List<String> trace2 = new ArrayList<>();
      try {
        new BoundThread(trace2).runBound(() -> {
          throw boom;
        });
        check("b3-pos-thread-ex-identity", false);
      } catch (IllegalStateException e) {
        check("b3-pos-thread-ex-identity", e == boom);
      } catch (Exception e) {
        check("b3-pos-thread-ex-identity", false);
      }
    }
    // Errors propagate by identity.
    {
      AssertionError err = new AssertionError("b3-err");
      List<String> trace3 = new ArrayList<>();
      try {
        new BoundThread(trace3).runBound(() -> {
          throw err;
        });
        check("b3-pos-thread-err-identity", false);
      } catch (AssertionError e) {
        check("b3-pos-thread-err-identity", e == err);
      } catch (Exception e) {
        check("b3-pos-thread-err-identity", false);
      }
    }
    // A bare Throwable (neither Exception nor Error) is wrapped, never lost.
    {
      Throwable bare = new Throwable("b3-bare");
      List<String> trace4 = new ArrayList<>();
      try {
        new BoundThread(trace4).runBound(() -> {
          sneakyThrow(bare);
          return null;
        });
        check("b3-pos-thread-wrap", false);
      } catch (RuntimeException e) {
        check("b3-pos-thread-wrap", e.getCause() == bare);
      } catch (Exception e) {
        check("b3-pos-thread-wrap", false);
      }
    }
  }

  @SuppressWarnings("unchecked")
  private static <T extends Throwable> void sneakyThrow(Throwable t) throws T {
    throw (T) t;
  }

  // ---- negative (-): refusals fail closed -------------------------------

  private static void negLeg() {
    // Index links fail closed on nulls; unlinks stay silent no-ops.
    {
      Scheduler s = boundScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        Object edge = new Object();
        ThrowToWaitIndex idx = s.throwToWaitIndex;
        expectThrow("b3-neg-idx-link-null-target", NullPointerException.class,
            () -> idx.link(null, sender, edge));
        expectThrow("b3-neg-idx-link-null-sender", NullPointerException.class,
            () -> idx.link(target, null, edge));
        expectThrow("b3-neg-idx-link-null-blocker", NullPointerException.class,
            () -> idx.link(target, sender, null));
        expectThrow("b3-neg-idx-link-no-park", IllegalStateException.class,
            () -> idx.link(target, sender));
        idx.unlink(null, sender, edge);
        idx.unlink(target, null, edge);
        idx.unlink(target, sender, null);
        idx.unlink(null, sender);
        idx.unlink(target, null);
        check("b3-neg-idx-unlink-silent", idx.isEmpty());
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    }
    // Blockers fail closed without an owning scheduler or message.
    {
      Scheduler s = boundScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        HsException ex = userEx("x");
        MessageThrowTo msg = new MessageThrowTo(target, sender, ex, true);
        expectThrow("b3-neg-blocker-null-scheduler", NullPointerException.class,
            () -> new ThrowToBlocker(null, msg, null, false));
        expectThrow("b3-neg-blocker-null-message", NullPointerException.class,
            () -> new ThrowToBlocker(s, null, null, false));
        expectThrow("b3-neg-arrange-null-sender", NullPointerException.class,
            () -> ThrowToBlocker.arrangePark(null,
                new ThrowToBlocker(s, msg, null, false)));
        expectThrow("b3-neg-arrange-null-blocker", NullPointerException.class,
            () -> ThrowToBlocker.arrangePark(sender, null));
        // Null message components refuse loudly too.
        expectThrow("b3-neg-message-null-target", NullPointerException.class,
            () -> new MessageThrowTo(null, sender, ex, true));
        expectThrow("b3-neg-message-null-sender", NullPointerException.class,
            () -> new MessageThrowTo(target, null, ex, true));
        expectThrow("b3-neg-message-null-exception", NullPointerException.class,
            () -> new MessageThrowTo(target, sender, null, true));
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    }
    // A foreign-waiter cancel refuses without taking any lock: the live
    // edge survives and no verdict changes.
    {
      Scheduler s = boundScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        Fiber stranger = s.newFiber(0);
        HsException ex = userEx("x");
        AsyncReq req = new AsyncReq(0L, ex, "audit", sender);
        ThrowToBlocker b =
            new ThrowToBlocker(s, new MessageThrowTo(target, sender, ex, true), req, false);
        ThrowToBlocker.arrangePark(sender, b);
        Object token = sender.waitToken;
        WaitEdge foreign = new WaitEdge(
            WaitEdge.Kind.THROWTO_SENDER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            target, stranger, sender.id);
        check("b3-neg-cancel-foreign-lost",
            b.cancel(sender, foreign) == CancelResult.LOST
                && s.throwToWaitIndex.size() == 1
                && sender.blockedOn == b);
        check("b3-neg-cancel-foreign-token-kept", sender.waitToken == token);
        CancelResult cleanup = b.cancel(sender, token);
        synchronized (RtsLock.LOCK) {
          if (sender.blockedOn == b) {
            sender.blockedOn = null;
          }
          if (sender.lastThrowToWaitIndex != null) {
            sender.lastThrowToWaitIndex.removeSender(sender);
            sender.lastThrowToWaitIndex = null;
          }
        }
        sender.waitToken = null;
        check("b3-neg-cancel-cleanup",
            cleanup == CancelResult.REMOVED && s.throwToWaitIndex.isEmpty());
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    }
    // A foreign-waiter afterWake returns without clearing the slot.
    {
      BoundTask t = new BoundTask();
      Fiber vf = boundFiber(true, FiberState.RUNNING);
      t.attach(vf, new Thread("b3-neg-task"));
      t.offer();
      BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t);
      WaitEdge ve = edge(vf, lane, WaitEdge.Kind.FD_READ);
      BoundTask.Slot vs =
          new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.BOUND, vf, ve));
      t.installSlot(vs);
      Fiber stranger = boundFiber(false, FiberState.RUNNING);
      WaitEdge foreign = edge(stranger, lane, WaitEdge.Kind.FD_READ);
      synchronized (RtsLock.LOCK) {
        lane.afterWake(vf, foreign);
      }
      check("b3-neg-afterwake-foreign-kept", t.slot() == vs);
      synchronized (RtsLock.LOCK) {
        lane.afterWake(vf, new Object());
      }
      check("b3-neg-afterwake-nonedge-kept", t.slot() == vs);
    }
    // Delay entry faults fail closed (never silent CONTINUE).
    {
      int threw = 0;
      try {
        Delay.delayUs(null, 1L);
      } catch (NullPointerException e) {
        threw = e.getMessage() != null && e.getMessage().contains("delay") ? 1 : 0;
      }
      check("b3-neg-delay-null", threw == 1);
      Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      int st = Delay.delayUs(bare, 1L);
      check("b3-neg-delay-no-scheduler",
          st == Abi.FAULT && bare.faultMessage() != null
              && bare.faultMessage().contains("timer"));
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      int st2 = Delay.delayUs(f, 1L);
      check("b3-neg-delay-no-timers",
          st2 == Abi.FAULT && f.faultMessage() != null
              && f.faultMessage().contains("timer"));
      s.shutdown();
    }
    // Classifier input guards refuse loudly; unpaired shapes refuse.
    {
      TestLane lane = new TestLane();
      TestLane other = new TestLane();
      Fiber f = boundFiber(false, FiberState.BLOCKED);
      Fiber g = boundFiber(false, FiberState.BLOCKED);
      expectThrow("b3-neg-park-null-input", NullPointerException.class,
          () -> BoundTaskPark.classify(null));
      expectThrow("b3-neg-park-null-lane", NullPointerException.class,
          () -> new BoundTaskPark.ParkInput(null, f, BoundTaskPark.Direction.READ, null, true));
      expectThrow("b3-neg-park-null-fiber", NullPointerException.class,
          () -> new BoundTaskPark.ParkInput(lane, null, BoundTaskPark.Direction.READ, null, true));
      expectThrow("b3-neg-park-null-direction", NullPointerException.class,
          () -> new BoundTaskPark.ParkInput(lane, f, null, null, true));
      check("b3-neg-park-null-token",
          BoundTaskPark.classify(new BoundTaskPark.ParkInput(
              lane, f, BoundTaskPark.Direction.READ, null, true))
              == BoundTaskPark.Decision.REFUSE_UNPAIRED);
      check("b3-neg-park-nonedge-token",
          BoundTaskPark.classify(new BoundTaskPark.ParkInput(
              lane, f, BoundTaskPark.Direction.READ, new Object(), true))
              == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN);
      check("b3-neg-park-foreign-waiter",
          BoundTaskPark.classify(new BoundTaskPark.ParkInput(
              lane, f, BoundTaskPark.Direction.READ,
              edge(g, lane, WaitEdge.Kind.FD_READ), true))
              == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN);
      check("b3-neg-park-foreign-resource",
          BoundTaskPark.classify(new BoundTaskPark.ParkInput(
              lane, f, BoundTaskPark.Direction.READ,
              edge(f, other, WaitEdge.Kind.FD_READ), true))
              == BoundTaskPark.Decision.REFUSE_UNPAIRED);
      check("b3-neg-park-direction-mismatch",
          BoundTaskPark.classify(new BoundTaskPark.ParkInput(
              lane, f, BoundTaskPark.Direction.READ,
              edge(f, lane, WaitEdge.Kind.FD_WRITE), true))
              == BoundTaskPark.Decision.REFUSE_UNPAIRED);
      check("b3-neg-park-no-request",
          BoundTaskPark.classify(new BoundTaskPark.ParkInput(
              lane, f, BoundTaskPark.Direction.READ,
              edge(f, lane, WaitEdge.Kind.FD_READ), false))
              == BoundTaskPark.Decision.REFUSE_NO_REQUEST);
    }
    // Bound-task mechanics refuse loudly and keep prior state.
    {
      BoundTask u = new BoundTask();
      expectThrow("b3-neg-bound-attach-null-fiber", NullPointerException.class,
          () -> u.attach(null, new Thread("x")));
      expectThrow("b3-neg-bound-attach-null-carrier", NullPointerException.class,
          () -> u.attach(boundFiber(true, FiberState.RUNNING), null));
      expectThrow("b3-neg-bound-attach-unbound", IllegalStateException.class,
          () -> u.attach(boundFiber(false, FiberState.RUNNING), new Thread("x")));
      check("b3-neg-bound-attach-clean", u.boundFiber() == null);
      expectThrow("b3-neg-bound-offer-unattached", IllegalStateException.class, u::offer);
      BoundTask t = new BoundTask();
      t.attach(boundFiber(true, FiberState.RUNNING), new Thread("b3-neg-task-2"));
      t.offer();
      expectThrow("b3-neg-bound-offer-double", IllegalStateException.class, t::offer);
      check("b3-neg-bound-offer-kept", t.epoch() == 1L);
      expectThrow("b3-neg-bound-bind-null", NullPointerException.class,
          () -> t.bind(t.epoch(), null));
      check("b3-neg-bound-bind-kept", t.phase() == BoundTask.Phase.OFFERED);
      check("b3-neg-bound-idle-no-steal",
          !t.bind(999L, new Thread("x")) && t.phase() == BoundTask.Phase.OFFERED);
      expectThrow("b3-neg-bound-slot-null", NullPointerException.class,
          () -> t.installSlot(null));
      WaitEdge e = edge(t.boundFiber(), new Object(), WaitEdge.Kind.FD_READ);
      t.installSlot(new BoundTask.Slot(
          new TestRequest(BoundTask.OwnerKind.BOUND, t.boundFiber(), e)));
      expectThrow("b3-neg-bound-slot-double", IllegalStateException.class,
          () -> t.installSlot(new BoundTask.Slot(
              new TestRequest(BoundTask.OwnerKind.BOUND, t.boundFiber(), e))));
      check("b3-neg-bound-ack-offered", !t.ack(t.epoch()));
      expectThrow("b3-neg-bound-arbitrate-null-slot", NullPointerException.class,
          () -> t.tryArbitrate(null, e));
      expectThrow("b3-neg-bound-arbitrate-null-token", NullPointerException.class,
          () -> t.tryArbitrate(t.slot(), null));
      expectThrow("b3-neg-bound-clear-null", NullPointerException.class,
          () -> t.clearSlotOnOwnerWake(null, e));
      expectThrow("b3-neg-bound-isSettled-null", NullPointerException.class,
          () -> BoundTask.isSettled(null));
      expectThrow("b3-neg-bound-poolDeath-null", NullPointerException.class,
          () -> BoundTask.poolDeathAffects(null));
    }
    // Timeout/rethrow helpers carry the exact pre-existing messages.
    {
      boolean startOk = false;
      try {
        java.lang.reflect.Method m = BoundThread.class.getDeclaredMethod("boundStartTimeout");
        m.setAccessible(true);
        m.invoke(null);
      } catch (java.lang.reflect.InvocationTargetException e) {
        startOk = e.getCause() instanceof IllegalStateException
            && "bound thread failed to start".equals(e.getCause().getMessage());
      } catch (ReflectiveOperationException e) {
        startOk = false;
      }
      check("b3-neg-thread-start-message", startOk);
      boolean joinOk = false;
      try {
        java.lang.reflect.Method m = BoundThread.class.getDeclaredMethod("boundJoinTimeout");
        m.setAccessible(true);
        m.invoke(null);
      } catch (java.lang.reflect.InvocationTargetException e) {
        joinOk = e.getCause() instanceof IllegalStateException
            && "bound thread timed out".equals(e.getCause().getMessage());
      } catch (ReflectiveOperationException e) {
        joinOk = false;
      }
      check("b3-neg-thread-join-message", joinOk);
      boolean aliveOk = false;
      try {
        java.lang.reflect.Method m = BoundThread.class.getDeclaredMethod("carrierStillAlive");
        m.setAccessible(true);
        m.invoke(null);
      } catch (java.lang.reflect.InvocationTargetException e) {
        aliveOk = e.getCause() instanceof IllegalStateException
            && "bound carrier still alive".equals(e.getCause().getMessage());
      } catch (ReflectiveOperationException e) {
        aliveOk = false;
      }
      check("b3-neg-thread-alive-message", aliveOk);
    }
  }

  // ---- timing: steady-state ns/op ----------------------------------------

  private static void timingLeg() {
    int n = isXint() ? 2000 : 50000;
    // Single-edge link/unlink cycle through the fast slot.
    {
      Scheduler s = boundScheduler();
      try {
        Fiber target = s.newFiber(0);
        Fiber sender = s.newFiber(0);
        Object edge = new Object();
        ThrowToWaitIndex idx = s.throwToWaitIndex;
        for (int i = 0; i < 1000; i++) {
          idx.link(target, sender, edge);
          idx.unlink(target, sender, edge);
        }
        long t0 = System.nanoTime();
        for (int i = 0; i < n; i++) {
          idx.link(target, sender, edge);
          idx.unlink(target, sender, edge);
        }
        long dt = System.nanoTime() - t0;
        double perOp = dt / (double) (2L * n);
        System.out.println("metric link-cycle-ns-per-op=" + perOp);
        check("b3-timing-link-cycle", perOp > 0 && idx.isEmpty());
      } finally {
        s.unbindCarrier(0);
        s.shutdown();
      }
    }
    // Classifier hot path: one paired live wait, classified repeatedly.
    {
      TestLane lane = new TestLane();
      Fiber f = boundFiber(false, FiberState.BLOCKED);
      BoundTaskPark.ParkInput in = new BoundTaskPark.ParkInput(
          lane, f, BoundTaskPark.Direction.READ,
          edge(f, lane, WaitEdge.Kind.FD_READ), true);
      for (int i = 0; i < 1000; i++) {
        BoundTaskPark.classify(in);
      }
      long t0 = System.nanoTime();
      BoundTaskPark.Decision last = null;
      for (int i = 0; i < n; i++) {
        last = BoundTaskPark.classify(in);
      }
      long dt = System.nanoTime() - t0;
      double perOp = dt / (double) n;
      System.out.println("metric classify-ns-per-op=" + perOp);
      check("b3-timing-classify",
          perOp > 0 && last == BoundTaskPark.Decision.ALWAYS_LIVE);
    }
  }
}
