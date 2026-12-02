// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Lane rts-throwto-fairness-deep: park/wake attribution + FIFO fairness for
 * the zero-allocation wake bypasses (Astra Item 1/5 follow-up on
 * Scheduler/Fiber/MVar).
 *
 * <p>Defect (fixed in {@link Scheduler} alongside this check): the
 * single-cap {@code postHandoffWakeLocked} bypass and the
 * {@code tryDirectWakeLocked} direct wake applied real owner wakes (BLOCKED
 * fiber requeued with matching token) without the {@link RtsCounters}
 * wake bump that the inbox-fallback {@code applyWake} performs. With
 * {@code -Dghcjvm.rts.counters=true} a contended MVar ping-pong or thread
 * ring therefore showed parks with no matching wakes: the hot path was
 * invisible to the counters while the cold fallback counted. The fix
 * attributes both bypass arms structurally (one bump per applied wake, no
 * benchmark, symbol, or workload identity on the path) so park/wake
 * pairings close in every mode.
 *
 * <p>Legs (INV-QUAL-007 triad inside one class), all 100% in-process Java:
 * regression — an MVar hand-off through the bypass wakes the waiter READY
 * with FIFO order and an empty inbox in every mode (fails before the slice
 * only on the counter delta, never on function); positive (+) — with
 * counters ON each bypass wake moves {@code fiberWake} by exactly one
 * (MVar bypass in both modes, direct wake in fast mode, inbox fallback in
 * default mode) and a 4-fiber ring advances its token exactly with no
 * starvation; negative (-) — a stale-token wake after cancel is a pure
 * no-op with zero wake movement, and all legs are silent-zero with
 * counters OFF.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.ThrowToFairnessCountersCheck}.
 */
public final class ThrowToFairnessCountersCheck {
  private ThrowToFairnessCountersCheck() {}

  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
  private static final boolean COUNTERS = RtsCounters.ENABLED;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  /** Read one counter from the deterministic report line. */
  private static long counterOf(String key) {
    String json = RtsCounters.reportJson();
    String needle = "\"" + key + "\":";
    int at = json.indexOf(needle);
    if (at < 0) {
      throw new AssertionError("missing counter " + key + " in " + json);
    }
    int s = at + needle.length();
    int e = s;
    while (e < json.length() && Character.isDigit(json.charAt(e))) {
      e++;
    }
    return Long.parseLong(json.substring(s, e));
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
        check("fair:pump-close", false, e.toString());
      }
    }
  }

  private static Fiber parkedFiber(Pump p) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.mountedCap = p.cap;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  private static void clearRunq(Pump p) {
    synchronized (RtsLock.LOCK) {
      p.cap.runq.clear();
    }
  }

  // ------------------------------------------------------- MVar bypass wake

  /**
   * One contended MVar hand-off through the zero-allocation bypass: the
   * waiter must wake READY with the handed value, the inbox must stay empty
   * (no fallback allocation on the hot path), and — the repaired defect —
   * {@code fiberWake} must move by exactly one when counters are ON.
   */
  private static void mvarBypassWakeLeg() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber taker = parkedFiber(p);
      long park0 = counterOf("fiberPark");
      long wake0 = counterOf("fiberWake");
      p.cap.dispatchingFiber = taker;
      int parked = mv.take(taker);
      check("fair:mvar-park", parked == Abi.BLOCK && taker.blockedOn == mv,
          "st=" + parked + " blockedOn=" + taker.blockedOn);
      if (parked != Abi.BLOCK) {
        return;
      }
      Object token = taker.waitToken;
      check("fair:mvar-token", token != null, "null token");
      Fiber putter = parkedFiber(p);
      putter.r[1] = Integer.valueOf(41);
      p.cap.dispatchingFiber = putter;
      int st = mv.put(putter);
      check("fair:mvar-handoff", st == Abi.CONTINUE, "st=" + st);
      Object got = taker.readHandoffRef(0);
      check("fair:mvar-value", Integer.valueOf(41).equals(got), "got=" + got);
      check("fair:mvar-ready", taker.state == FiberState.READY && taker.blockedOn == null,
          "state=" + taker.state + " blockedOn=" + taker.blockedOn);
      check("fair:mvar-bypass", p.cap.inbox.isEmpty(), "fallback allocated on hot path");
      if (COUNTERS) {
        check("fair:count-bypass-wake", counterOf("fiberWake") - wake0 == 1,
            "wake=" + counterOf("fiberWake"));
        // Park/wake pairing closes: the single park above meets its single
        // bypass wake (no invisible hot-path wakes, no double counts).
        check("fair:count-park-pair", counterOf("fiberPark") - park0 == 1,
            "park=" + counterOf("fiberPark"));
      } else {
        check("fair:off-wake-zero", counterOf("fiberWake") == 0, RtsCounters.reportJson());
      }
    }
  }

  // ------------------------------------------------------- direct wake

  private static final class StubBlocker implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }
  }

  private static final class ResumeCode extends Code {
    static final ResumeCode CODE = new ResumeCode();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<fair-resume>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("resume ran during fairness check");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /**
   * Direct resource wake: in fast mode {@code tryDirectWakeLocked} applies
   * inline (no inbox allocation) and must attribute exactly one wake; in
   * default mode it declines and the exact inbox fallback applies the same
   * single wake. Both close the park/wake pairing.
   */
  private static void directWakeLeg() {
    try (Pump p = new Pump()) {
      Fiber f = parkedFiber(p);
      clearRunq(p);
      f.next = ResumeCode.FRAME;
      StubBlocker stub = new StubBlocker();
      WaitEdge edge = new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          stub, f, f.id);
      Object tok = Fiber.park(f, stub, edge);
      check("fair:direct-park", tok == edge && f.state == FiberState.BLOCKED, "tok=" + tok);
      long wake0 = counterOf("fiberWake");
      boolean direct;
      synchronized (RtsLock.LOCK) {
        p.cap.dispatchingFiber = p.main;
        direct = p.sched.tryDirectWakeLocked(f, edge, stub);
      }
      if (FAST_MODE) {
        check("fair:direct-applied", direct, "declined in fast mode");
        check("fair:direct-ready", f.state == FiberState.READY && f.blockedOn == null,
            "state=" + f.state);
        check("fair:direct-quiet", p.cap.inbox.isEmpty(), "fallback allocated");
        if (COUNTERS) {
          check("fair:count-direct-wake", counterOf("fiberWake") - wake0 == 1,
              "wake=" + counterOf("fiberWake"));
        }
      } else {
        check("fair:direct-declined", !direct, "applied outside fast mode");
        p.sched.postToOwner(f, new MessageWakeup(f, edge));
        p.cap.drainInbox();
        check("fair:direct-fallback-ready",
            f.state == FiberState.READY && f.blockedOn == null, "state=" + f.state);
        if (COUNTERS) {
          check("fair:count-fallback-wake", counterOf("fiberWake") - wake0 == 1,
              "wake=" + counterOf("fiberWake"));
        }
      }
      if (!COUNTERS) {
        check("fair:off-direct-zero", counterOf("fiberWake") == 0, RtsCounters.reportJson());
      }
    }
  }

  // ------------------------------------------------------- stale wake

  /**
   * Negative: a wake with a pre-cancel token is a pure no-op — the fiber
   * stays in its cancel-applied state and {@code fiberWake} never moves.
   */
  private static void staleWakeLeg() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber u = parkedFiber(p);
      p.cap.dispatchingFiber = u;
      check("fair:stale-park", mv.take(u) == Abi.BLOCK, "take did not park");
      Object stale = u.waitToken;
      check("fair:stale-token", stale != null, "null token");
      check("fair:stale-cancel", mv.cancel(u), "cancel refused");
      check("fair:stale-cancel-state",
          u.state == FiberState.READY && u.blockedOn == null && mv.waiters() == 0,
          "state=" + u.state);
      long wake0 = counterOf("fiberWake");
      p.cap.dispatchingFiber = p.main;
      p.sched.postHandoffWake(u, stale);
      p.cap.drainInbox();
      check("fair:stale-noop",
          u.state == FiberState.READY && u.blockedOn == null && mv.waiters() == 0
              && p.cap.inbox.isEmpty(),
          "state=" + u.state);
      if (COUNTERS) {
        check("fair:count-stale-zero", counterOf("fiberWake") - wake0 == 0,
            "wake=" + counterOf("fiberWake"));
      }
    }
  }

  // ------------------------------------------------------- FIFO ring

  /**
   * Fairness: three takers park in order and three puts wake them
   * head-first; a 4-fiber token ring then advances its token exactly with
   * no starvation and no inbox fallback anywhere on the hot path.
   */
  private static void fifoRingLeg() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber[] ts = new Fiber[3];
      for (int i = 0; i < 3; i++) {
        ts[i] = parkedFiber(p);
        p.cap.dispatchingFiber = ts[i];
        check("fair:fifo-park[" + i + "]", mv.take(ts[i]) == Abi.BLOCK, "");
      }
      Fiber putter = parkedFiber(p);
      String[] vals = {"k1", "k2", "k3"};
      for (int i = 0; i < 3; i++) {
        p.cap.dispatchingFiber = putter;
        putter.r[1] = vals[i];
        check("fair:fifo-put[" + i + "]", mv.put(putter) == Abi.CONTINUE, "");
        check("fair:fifo-order[" + i + "]", vals[i].equals(ts[i].readHandoffRef(0)),
            "got=" + ts[i].readHandoffRef(0));
      }
      check("fair:fifo-drained", mv.waiters() == 0 && mv.isEmpty(), "");
      // Token ring: one token traverses 4 MVars, each hop handing off to
      // the next waiter and re-parking on its own cell.
      int k = 4;
      int hops = 16;
      int seed = 7;
      MVar[] ring = new MVar[k];
      Fiber[] ws = new Fiber[k];
      for (int i = 0; i < k; i++) {
        ring[i] = new MVar();
        ws[i] = parkedFiber(p);
        p.cap.dispatchingFiber = ws[i];
        int st = ring[i].take(ws[i]);
        check("fair:ring-park[" + i + "]", st == Abi.BLOCK, "st=" + st);
      }
      p.cap.dispatchingFiber = p.main;
      p.main.r[1] = Integer.valueOf(seed);
      check("fair:ring-seed", ring[0].put(p.main) == Abi.CONTINUE, "");
      boolean advancing = ws[0].state == FiberState.READY
          && Integer.valueOf(seed).equals(ws[0].readHandoffRef(0));
      check("fair:ring-seeded", advancing, "");
      if (!advancing) {
        return;
      }
      for (int h = 0; h < hops; h++) {
        int i = h % k;
        int j = (h + 1) % k;
        Fiber w = ws[i];
        if (w.state != FiberState.READY) {
          check("fair:ring-hop[" + h + "]", false, "fiber " + i + " starved");
          return;
        }
        // Dispatch: the woken fiber runs (mirrors the P2 twin dispatcher).
        w.state = FiberState.RUNNING;
        p.cap.dispatchingFiber = w;
        Object v = w.readHandoffRef(0);
        if (!(v instanceof Integer iv)) {
          check("fair:ring-hop[" + h + "]", false, "non-integer handoff");
          return;
        }
        p.cap.dispatchingFiber = w;
        w.r[1] = Integer.valueOf(iv.intValue() + 1);
        if (ring[j].put(w) != Abi.CONTINUE) {
          check("fair:ring-hop[" + h + "]", false, "put failed");
          return;
        }
        p.cap.dispatchingFiber = w;
        if (ring[i].take(w) != Abi.BLOCK) {
          check("fair:ring-hop[" + h + "]", false, "re-park failed");
          return;
        }
        Object got = ws[j].readHandoffRef(0);
        if (!Integer.valueOf(seed + h + 1).equals(got)) {
          check("fair:ring-hop[" + h + "]", false, "got=" + got);
          return;
        }
      }
      check("fair:ring-final",
          Integer.valueOf(seed + hops).equals(ws[hops % k].readHandoffRef(0)), "");
      check("fair:ring-inbox", p.cap.inbox.isEmpty(), "fallback allocated on hot path");
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      System.out.println("FAIL fair:cli-args: this check takes no arguments");
      System.exit(1);
    }
    failures = 0;
    mvarBypassWakeLeg();
    directWakeLeg();
    staleWakeLeg();
    fifoRingLeg();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("throwto-fairness-counters ok");
  }
}
