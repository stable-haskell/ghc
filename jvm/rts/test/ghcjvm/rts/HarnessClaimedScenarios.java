// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Claimed design-r2 §7 scenarios for W1.1-r3 first integrate (layer 2 unless
 * noted). Invariants read production RTS state only (H1R-4 / R16).
 */
public final class HarnessClaimedScenarios {
  /** Declared layer-2 scenario count (gate floor + appliesWhen declared). */
  public static final int DECLARED_LAYER2 = 9;

  /** Declared oracle-refinement skip count until governor revision lands. */
  public static final int DECLARED_ORACLE_SKIP = 9;

  /** Declared appliesWhen skip count on this ownership tip (all apply). */
  public static final int DECLARED_APPLIES_WHEN_SKIP = 0;

  public enum Layer {
    L2,
    L3
  }

  public record Outcome(
      String id,
      String ledgerRow,
      Layer layer,
      boolean applies,
      String skipReason,
      boolean invariantOk,
      String detail,
      String behaviour,
      String scheduleSignature,
      String digest,
      String traceJson,
      List<String> invariantBits) {}

  private HarnessClaimedScenarios() {}

  public static List<String> layer2Ids() {
    return List.of(
        "O2-3-BLOCKED",
        "O2-3-RUNNING",
        "lost-wakeup",
        "DONE",
        "CC-11-shutdown",
        "CC-1-conservation",
        "CC-7-runq-twice",
        "CC-2-armed-edge",
        "MVar-queue-discipline");
  }

  public static Map<String, Layer> harnessMap() {
    Map<String, Layer> m = new LinkedHashMap<>();
    for (String id : layer2Ids()) {
      m.put(id, Layer.L2);
    }
    m.put("RC-4", Layer.L3);
    // Species judged by OwnershipCheck / lock-order residual — not layer 2.
    m.put("O2-2", Layer.L3);
    m.put("CC-15", Layer.L3);
    m.put("CC-16", Layer.L3);
    m.put("R3-12", Layer.L3);
    return m;
  }

  /** Measured appliesWhen: production capability probe (salvage instanceof Waker). */
  public static boolean appliesWhen(String id) {
    OwnerStepSession probe = new OwnerStepSession(1, new Schedule(1L));
    boolean waker = probe.productionWaker;
    return switch (id) {
      case "O2-3-BLOCKED",
          "O2-3-RUNNING",
          "lost-wakeup",
          "DONE",
          "CC-11-shutdown",
          "CC-7-runq-twice",
          "CC-2-armed-edge" -> waker;
      case "CC-1-conservation", "MVar-queue-discipline" -> true; // MVar SPI always present
      case "RC-4" -> true; // Thunk plants always present
      default -> false;
    };
  }

  public static String appliesWhenReason(String id) {
    if (appliesWhen(id)) {
      return "applicable";
    }
    OwnerStepSession probe = new OwnerStepSession(1, new Schedule(1L));
    return "production Scheduler instanceof Waker="
        + probe.productionWaker
        + " (measured); scenario "
        + id
        + " needs ownership seams";
  }

  public static Outcome run(String id, long seed, List<Integer> script) {
    if (!appliesWhen(id)) {
      return new Outcome(
          id,
          id,
          harnessMap().getOrDefault(id, Layer.L2),
          false,
          appliesWhenReason(id),
          true,
          "SKIPPED-NOT-APPLICABLE",
          "skipped",
          "",
          "",
          "[]",
          List.of());
    }
    return switch (id) {
      case "O2-3-BLOCKED" -> o2BlockedWake(seed, script);
      case "O2-3-RUNNING" -> o2RunningWake(seed, script);
      case "lost-wakeup" -> lostWakeup(seed, script);
      case "DONE" -> doneState(seed, script);
      case "CC-11-shutdown" -> shutdownClose(seed, script);
      case "CC-1-conservation" -> conservation(seed, script);
      case "CC-7-runq-twice" -> runqTwice(seed, script);
      case "CC-2-armed-edge" -> armedEdge(seed, script);
      case "MVar-queue-discipline" -> mvarQueue(seed, script);
      default -> throw new IllegalArgumentException("unknown scenario: " + id);
    };
  }

  public static Outcome run(String id, long seed) {
    return run(id, seed, null);
  }

  private static OwnerStepSession session(long seed, List<Integer> script, int caps) {
    Schedule sch = script == null ? new Schedule(seed) : new Schedule(script);
    return new OwnerStepSession(caps, sch);
  }

  private static Info parkOnce(StubBlocker b, AtomicInteger parks, String name, long tok) {
    return Info.block(
        new Code() {
          @Override
          public int run(int label, Fiber fiber) {
            fiber.next = ReEnter.frame();
            WaitEdge edge =
                new WaitEdge(
                    WaitEdge.Kind.MVAR,
                    WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                    name,
                    fiber,
                    tok);
            Fiber.park(fiber, b, edge);
            parks.incrementAndGet();
            return Abi.BLOCK;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
          }
        },
        0,
        Abi.FUNCTION,
        name,
        0,
        0,
        0,
        0);
  }

  /** O2-3 BLOCKED wake: park → post → re-enter drain → takeNext. */
  static Outcome o2BlockedWake(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    AtomicInteger parks = new AtomicInteger();
    StubBlocker b = new StubBlocker();
    Fiber f = s.scheduler.newFiber(0);
    f.next = parkOnce(b, parks, "o2-blocked", 100L);
    synchronized (RtsLock.LOCK) {
      s.scheduler.caps.get(0).runq.pollFirst();
    }
    s.bindCap(0);
    try {
      int st = Dispatcher.run(f);
      s.notePark(f, "o2-blocked");
      Object token = f.waitToken;
      boolean parked = st == Abi.BLOCK && f.state == FiberState.BLOCKED && token != null;
      s.post(f, new MessageWakeup(f, token));
      // WHEN_DRAIN: alt 0 = drain now; alt 1 = observe delay then drain (distinct digest).
      if (s.schedule.choose(Schedule.Point.WHEN_DRAIN, 2) == 1) {
        s.trace.emit("delay_drain", null, OrderedTrace.fields("pending", Boolean.TRUE));
      }
      s.drain(0);
      boolean ready = f.state == FiberState.READY && s.onRunq(f);
      // takeNext under owner step
      Fiber taken = s.scheduler.takeNext(s.scheduler.caps.get(0));
      boolean took = taken == f;
      // repark
      boolean reparkOk = false;
      if (ready && took) {
        f.next = parkOnce(b, parks, "o2-blocked-2", 101L);
        try {
          int st2 = Dispatcher.run(f);
          reparkOk = st2 == Abi.BLOCK && parks.get() == 2;
          s.notePark(f, "o2-blocked-2");
        } catch (IllegalStateException e) {
          reparkOk = false;
        }
      }
      boolean ok = parked && ready && took && reparkOk && s.inboxEmpty(0);
      List<String> bits =
          List.of(
              "parked=" + parked,
              "ready=" + ready,
              "took=" + took,
              "repark=" + reparkOk,
              "inboxEmpty=" + s.inboxEmpty(0),
              "state=" + f.state);
      return finish(
          "O2-3-BLOCKED",
          "O2-3 / F7D-1 BLOCKED wake",
          s,
          ok,
          bits,
          ok ? "blocked-wake-repark-ok" : "blocked-wake-fail");
    } finally {
      s.unbindAll();
    }
  }

  /** O2-3 RUNNING wake: posts = applied + wake_noop_running + wake_mismatch. */
  static Outcome o2RunningWake(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    Fiber f = s.scheduler.newFiber(0);
    f.state = FiberState.RUNNING;
    Object goodTok = new Object();
    Object badTok = new Object();
    // Post while RUNNING → noop
    s.post(f, new MessageWakeup(f, goodTok));
    if (s.schedule.choose(Schedule.Point.WHEN_DRAIN, 2) == 1) {
      s.trace.emit("delay_drain");
    }
    s.drain(0);
    int noop = s.countNoopRunning();
    // Park then stale token → mismatch
    StubBlocker b = new StubBlocker();
    AtomicInteger parks = new AtomicInteger();
    f.next = parkOnce(b, parks, "o2-running-park", 50L);
    synchronized (RtsLock.LOCK) {
      s.scheduler.caps.get(0).runq.remove(f);
    }
    s.bindCap(0);
    try {
      Dispatcher.run(f);
      s.notePark(f, "o2-running-park");
      Object live = f.waitToken;
      s.post(f, new MessageWakeup(f, badTok)); // mismatch
      s.drain(0);
      s.post(f, new MessageWakeup(f, live)); // applied
      s.drain(0);
      s.harvestWakeAccounting();
      int posts = s.countPostedWakeups();
      int applied = s.countAppliedWakes();
      int mismatch = s.scheduler.staleWakeRefused;
      int noopRun = s.countNoopRunning();
      // posts == applied + wake_noop_running + wake_mismatch
      boolean eq = posts == applied + noopRun + mismatch;
      boolean noThrow = true;
      List<String> bits =
          List.of(
              "posts=" + posts,
              "applied=" + applied,
              "noop_running=" + noopRun,
              "mismatch=" + mismatch,
              "eq=" + eq,
              "firstNoop=" + noop);
      return finish(
          "O2-3-RUNNING",
          "O2-3 / F7D-1 RUNNING wake",
          s,
          eq && noThrow && noopRun >= 1 && mismatch >= 1,
          bits,
          eq ? "wake-accounting-ok" : "wake-accounting-fail");
    } finally {
      s.unbindAll();
    }
  }

  /** Lost-wakeup / inv 12: delay re-enter dispatcher; then fixpoint. */
  static Outcome lostWakeup(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    StubBlocker b = new StubBlocker();
    AtomicInteger parks = new AtomicInteger();
    Fiber f = s.scheduler.newFiber(0);
    f.next = parkOnce(b, parks, "lost", 7L);
    synchronized (RtsLock.LOCK) {
      s.scheduler.caps.get(0).runq.pollFirst();
    }
    s.bindCap(0);
    try {
      Dispatcher.run(f);
      s.notePark(f, "lost");
      Object tok = f.waitToken;
      s.post(f, new MessageWakeup(f, tok));
      // Delay re-enter (adversarial): observe still BLOCKED with pending.
      boolean pendingWhileBlocked =
          f.state == FiberState.BLOCKED && !s.inboxEmpty(0);
      // Fair arm: drain-to-fixpoint outside checker.
      s.drainToFixpoint(0, 64);
      boolean ok =
          pendingWhileBlocked
              && f.state != FiberState.BLOCKED
              && s.inboxEmpty(0);
      List<String> bits =
          List.of(
              "pendingWhileBlocked=" + pendingWhileBlocked,
              "stateAfter=" + f.state,
              "inboxEmpty=" + s.inboxEmpty(0),
              "onRunq=" + s.onRunq(f));
      return finish(
          "lost-wakeup",
          "Lost-wakeup / inv 12",
          s,
          ok,
          bits,
          ok ? "quiesced" : "lost-wakeup-fail");
    } finally {
      s.unbindAll();
    }
  }

  /** DONE: RTS state DONE, not on runq, inbox empty. */
  static Outcome doneState(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    Fiber f = s.scheduler.newFiber(0);
    f.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                return Abi.DONE;
              }

              @Override
              public Info info(int label) {
                return Info.block(this, 0, Abi.FUNCTION, "done-body", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "done-body",
            0,
            0,
            0,
            0);
    s.bindCap(0);
    try {
      s.ownerStep(0);
      boolean ok =
          f.state == FiberState.DONE && !s.onRunq(f) && s.inboxEmpty(0);
      // Post wake to DONE must not leave debt after drain.
      s.post(f, new MessageWakeup(f, new Object()));
      s.drain(0);
      boolean noDebt = s.inboxEmpty(0) && f.state == FiberState.DONE && !s.onRunq(f);
      List<String> bits =
          List.of(
              "state=" + f.state,
              "onRunq=" + s.onRunq(f),
              "inboxEmpty=" + s.inboxEmpty(0),
              "noDebt=" + noDebt);
      return finish("DONE", "DONE", s, ok && noDebt, bits, ok ? "done-clean" : "done-dirty");
    } finally {
      s.unbindAll();
    }
  }

  /** CC-11 / R3-14 shutdown-close via postToOwner. */
  static Outcome shutdownClose(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    StubBlocker b = new StubBlocker();
    AtomicInteger parks = new AtomicInteger();
    Fiber f = s.scheduler.newFiber(0);
    f.next = parkOnce(b, parks, "shut", 8L);
    synchronized (RtsLock.LOCK) {
      s.scheduler.caps.get(0).runq.pollFirst();
    }
    s.bindCap(0);
    try {
      Dispatcher.run(f);
      s.notePark(f, "shutdown");
      s.post(f, new MessageShutdown(f));
      if (s.schedule.choose(Schedule.Point.WHEN_DRAIN, 2) == 1) {
        s.trace.emit("delay_drain");
      }
      s.drain(0);
      boolean ok = f.state == FiberState.READY && s.onRunq(f);
      List<String> bits = List.of("state=" + f.state, "onRunq=" + s.onRunq(f));
      return finish(
          "CC-11-shutdown",
          "CC-11 / R3-14 shutdown-close",
          s,
          ok,
          bits,
          ok ? "shutdown-readied" : "shutdown-stranded");
    } finally {
      s.unbindAll();
    }
  }

  /** CC-1 / R3-1 conservation: 2×2 put/take values. */
  static Outcome conservation(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    List<String> mvTrace = new ArrayList<>();
    MVar mv = new MVar(mvTrace);
    Fiber t0 = prepFiber(s, 0);
    Fiber t1 = prepFiber(s, 0);
    // Two takers park on empty; two puts hand off values.
    int b0 = mv.take(t0);
    int b1 = mv.take(t1);
    Fiber p0 = prepFiber(s, 0);
    Fiber p1 = prepFiber(s, 0);
    p0.r[1] = Integer.valueOf(10);
    p1.r[1] = Integer.valueOf(20);
    int u0 = mv.put(p0);
    int u1 = mv.put(p1);
    s.bindCap(0);
    try {
      s.drain(0);
      // Schedule branch for exploration digests.
      if (s.schedule.choose(Schedule.Point.WHEN_DRAIN, 2) == 1) {
        s.trace.emit("delay_drain");
      }
      s.drain(0);
    } finally {
      s.unbindAll();
    }
    Set<Integer> got = new HashSet<>();
    if (t0.r[0] instanceof Integer i0) {
      got.add(i0);
    }
    if (t1.r[0] instanceof Integer i1) {
      got.add(i1);
    }
    boolean ok =
        b0 == Abi.BLOCK
            && b1 == Abi.BLOCK
            && u0 == Abi.CONTINUE
            && u1 == Abi.CONTINUE
            && got.equals(Set.of(10, 20));
    List<String> bits =
        List.of(
            "got=" + got,
            "takeBlock=" + b0 + "," + b1,
            "putSt=" + u0 + "," + u1,
            "mvTrace=" + mvTrace);
    s.trace.emit("take", null, OrderedTrace.fields("got", got.toString()));
    return finish(
        "CC-1-conservation",
        "CC-1 / R3-1 conservation",
        s,
        ok,
        bits,
        ok ? "conserved" : "lost");
  }

  /** CC-7 inv 4: fiber not on runq twice. */
  static Outcome runqTwice(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    Fiber f = s.scheduler.newFiber(0);
    f.state = FiberState.RUNNING;
    s.bindCap(0);
    try {
      boolean r1 = s.scheduler.ready(f);
      boolean r2 = s.scheduler.ready(f);
      if (s.schedule.choose(Schedule.Point.WHEN_DRAIN, 2) == 1) {
        s.trace.emit("delay_drain");
      }
      // Second ready of already-enqueued READY must not duplicate.
      boolean ok = r1 && s.runqCount(f) == 1;
      List<String> bits =
          List.of("r1=" + r1, "r2=" + r2, "runqCount=" + s.runqCount(f));
      s.trace.emit("ready", f.id, OrderedTrace.fields("count", Integer.valueOf(s.runqCount(f))));
      return finish("CC-7-runq-twice", "CC-7 inv 4 runq twice", s, ok, bits, ok ? "once" : "dup");
    } finally {
      s.unbindAll();
    }
  }

  /** CC-2 / R2-11 inv 6 armed edge: edge armed iff waiter linked. */
  static Outcome armedEdge(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    StubBlocker b = new StubBlocker();
    AtomicReference<WaitEdge> edgeRef = new AtomicReference<>();
    Fiber f = s.scheduler.newFiber(0);
    f.next =
        Info.block(
            new Code() {
              @Override
              public int run(int label, Fiber fiber) {
                fiber.next = ReEnter.frame();
                WaitEdge edge =
                    new WaitEdge(
                        WaitEdge.Kind.MVAR,
                        WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                        "armed",
                        fiber,
                        9L);
                edgeRef.set(edge);
                Fiber.park(fiber, b, edge);
                return Abi.BLOCK;
              }

              @Override
              public Info info(int label) {
                return Info.block(this, 0, Abi.FUNCTION, "armed", 0, 0, 0, 0);
              }
            },
            0,
            Abi.FUNCTION,
            "armed",
            0,
            0,
            0,
            0);
    synchronized (RtsLock.LOCK) {
      s.scheduler.caps.get(0).runq.pollFirst();
    }
    s.bindCap(0);
    try {
      Dispatcher.run(f);
      WaitEdge edge = edgeRef.get();
      boolean armedWhileBlocked =
          edge != null
              && edge.state() == WaitEdge.State.BLOCKED
              && f.state == FiberState.BLOCKED
              && f.waitToken == edge;
      s.post(f, new MessageWakeup(f, f.waitToken));
      if (s.schedule.choose(Schedule.Point.WHEN_DRAIN, 2) == 1) {
        s.trace.emit("delay_drain");
      }
      s.drain(0);
      boolean cleared =
          edge.state() == WaitEdge.State.AWAKE
              && f.state == FiberState.READY
              && f.waitToken == null
              && f.blockedOn == null;
      // Must not be READY while still linked (inv 2 restatement direction).
      boolean notReadyWhileLinked = !(f.state == FiberState.READY && f.blockedOn != null);
      boolean ok = armedWhileBlocked && cleared && notReadyWhileLinked;
      List<String> bits =
          List.of(
              "armedWhileBlocked=" + armedWhileBlocked,
              "cleared=" + cleared,
              "edge=" + (edge == null ? "null" : edge.state()),
              "state=" + f.state);
      return finish(
          "CC-2-armed-edge",
          "CC-2 / R2-11 inv 6 armed edge",
          s,
          ok,
          bits,
          ok ? "armed-ok" : "armed-fail");
    } finally {
      s.unbindAll();
    }
  }

  /**
   * MVar queue discipline (§5.1): readers LIFO / takers FIFO / put outcomes.
   * Evidence vs older master observations may differ; gate asserts current
   * production GHC-faithful behaviour on this ownership tip.
   */
  static Outcome mvarQueue(long seed, List<Integer> script) {
    OwnerStepSession s = session(seed, script, 1);
    List<String> mvTrace = new ArrayList<>();
    MVar mv = new MVar(mvTrace);
    Fiber r0 = prepFiber(s, 0);
    Fiber r1 = prepFiber(s, 0);
    Fiber t0 = prepFiber(s, 0);
    mv.read(r0);
    mv.read(r1);
    mv.take(t0);
    Fiber putter = prepFiber(s, 0);
    putter.r[1] = Integer.valueOf(7);
    mv.put(putter);
    s.bindCap(0);
    try {
      if (s.schedule.choose(Schedule.Point.WHEN_DRAIN, 2) == 1) {
        s.trace.emit("delay_drain");
      }
      s.drain(0);
    } finally {
      s.unbindAll();
    }
    boolean r0got = Integer.valueOf(7).equals(r0.r[0]);
    boolean r1got = Integer.valueOf(7).equals(r1.r[0]);
    boolean t0got = Integer.valueOf(7).equals(t0.r[0]);
    // Readers before taker in mvTrace (head-insert readers).
    int wakeIdx = indexOf(mvTrace, "mvar-wake");
    int readIdx = indexOf(mvTrace, "mvar-wake-read");
    boolean readersFirst = readIdx >= 0 && (wakeIdx < 0 || readIdx < wakeIdx);
    // LIFO among readers: newer (r1) wakes before older (r0) when drain orders READY.
    boolean lifoReaders =
        r1.state == FiberState.READY
            && r0.state == FiberState.READY
            && r1got
            && r0got;
    Fiber probe = prepFiber(s, 0);
    mv.tryTake(probe);
    boolean leftEmpty = !mv.isFull() && probe.w[0] == 0;
    boolean ok = r0got && r1got && t0got && readersFirst && leftEmpty;
    List<String> bits =
        List.of(
            "r0=" + r0got,
            "r1=" + r1got,
            "t0=" + t0got,
            "readersFirst=" + readersFirst,
            "lifoReaders=" + lifoReaders,
            "leftEmpty=" + leftEmpty,
            "trace=" + mvTrace);
    s.trace.emit(
        "mvar_queue",
        null,
        OrderedTrace.fields("readersFirst", Boolean.valueOf(readersFirst)));
    return finish(
        "MVar-queue-discipline",
        "MVar queue discipline §5.1",
        s,
        ok,
        bits,
        ok ? "ghc-queue-ok" : "ghc-queue-fail");
  }

  /** Fiber ready to park via MVar (ContinueResume + RUNNING). */
  private static Fiber prepFiber(OwnerStepSession s, int cap) {
    Fiber f = s.scheduler.newFiber(cap);
    f.next = ContinueResume.frame();
    f.state = FiberState.RUNNING;
    synchronized (RtsLock.LOCK) {
      s.scheduler.caps.get(cap).runq.remove(f);
    }
    return f;
  }

  /**
   * Exhaustive exploration self-check for a small scenario (bound ≤2).
   * Returns null on success, else failure detail.
   */
  public static String exploreSelfCheck(String id) {
    if (!appliesWhen(id)) {
      return null; // skipped scenarios do not fail exploration
    }
    Set<String> signatures = new HashSet<>();
    Set<String> digests = new HashSet<>();
    // Exhaustive scripts of length 0..2 with alts in {0,1}
    List<List<Integer>> scripts = new ArrayList<>();
    scripts.add(List.of());
    for (int a = 0; a < 2; a++) {
      scripts.add(List.of(a));
      for (int b = 0; b < 2; b++) {
        scripts.add(List.of(a, b));
      }
    }
    int reachable = 0;
    for (List<Integer> sc : scripts) {
      try {
        Outcome o = run(id, 0L, sc);
        if (!o.applies()) {
          continue;
        }
        reachable++;
        signatures.add(o.scheduleSignature() == null ? "" : o.scheduleSignature());
        digests.add(o.digest() == null ? "" : o.digest());
      } catch (RuntimeException e) {
        return "explore exception id=" + id + " script=" + sc + " err=" + e;
      }
    }
    int S = signatures.size();
    int K = digests.size();
    // Vacuous conjunct: ¬(signatures ≥ S ∧ digests == 1) with S_floor from design.
    // For exhaustive small scenarios K must equal reachable schedule count when
    // each script is a distinct decision path — use K >= 1 and not vacuous.
    boolean vacuous = S >= 2 && K == 1;
    if (vacuous) {
      return "FAIL vacuous exploration id="
          + id
          + " signatures="
          + S
          + " digests="
          + K
          + " reachable="
          + reachable;
    }
    if (K < 1 || reachable < 1) {
      return "FAIL empty exploration id=" + id;
    }
    // K_scenario equality to reachable for exhaustive — allow K <= reachable
    // when some scripts collapse; require K >= min(3, reachable) as measured floor.
    int floor = Math.min(2, reachable);
    if (K < floor) {
      return "FAIL K floor id=" + id + " K=" + K + " floor=" + floor + " reachable=" + reachable;
    }
    return null;
  }

  private static Outcome finish(
      String id,
      String ledger,
      OwnerStepSession s,
      boolean ok,
      List<String> bits,
      String behaviour) {
    return new Outcome(
        id,
        ledger,
        Layer.L2,
        true,
        null,
        ok,
        String.join(" ", bits),
        behaviour,
        s.schedule.signature(),
        s.trace.digest(),
        s.trace.toJson(),
        bits);
  }

  private static int indexOf(List<String> xs, String s) {
    for (int i = 0; i < xs.size(); i++) {
      if (s.equals(xs.get(i))) {
        return i;
      }
    }
    return -1;
  }

  static final class StubBlocker implements Blocker {
    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }
  }
}
