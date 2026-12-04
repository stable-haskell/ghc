// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Quiet-step fusion guard (P0 lane {@code perf(thread-ring-b2)}): pins the
 * production thread-handoff dispatch contract — the fused single-step
 * ({@link Scheduler#tryBeginFastDispatch} / {@link Scheduler#runFastDispatch})
 * and chained-batch ({@link Scheduler#runFastDispatchBatch}) paths engage
 * whenever the step is quiet (untraced, single capability, owning carrier,
 * empty inbox, no pending migration, off-cadence tick, no due timers, no
 * armed timeout, no owed weak pass), in every profile.
 *
 * <p>Measurement basis: the {@code thread-ring:default} Temurin-25 warm
 * profile ({@code allowUserFfi=true},
 * untraced) makes {@link Scheduler#isFastRuntime} unconditionally true,
 * so the fused dispatch is the production path. Past waves fused the
 * per-hop turn to one lock section plus the wake-gate reads; the remaining
 * per-64-hop cost was one full slow step at every ingress-cadence
 * boundary. This lane fuses that boundary too (See Note [Fused Cadence
 * Ingress] in {@link Scheduler}): a quiet boundary entry serves the
 * ingress inline and keeps chaining, and this check pins that contract —
 * any change that stops the fused paths (or the fused ingress) from
 * engaging, or that alters wake/chain/throwTo/migration verdicts, fails
 * loudly here first. All legs are 100% general-purpose (INV-QUAL-006: no
 * benchmark, symbol, or workload names anywhere on these paths); timer,
 * async-delivery, throwTo-edge, and capability-affinity legs are untouched
 * (INV-RTS-001/002/004).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad:
 *
 * <ul>
 *   <li>Regression (fusion uptake): in untraced modes a quiet {@code BLOCK}
 *   ring driven through {@code stepCapabilityBatch} chains ({@code ran >
 *   1}); in traced default mode the exact slow path runs instead ({@code ran
 *   <= 1}). Either arm inverts if the fused dispatch stops engaging (or the
 *   slow path starts batching), so a dispatch-mechanics regression fails
 *   here first.
 *   <li>Positive ({@code +}): a token ring driven through {@code
 *   stepCapability} moves the exact counter with empty cells and a quiet
 *   inbox in both modes (verdict-identical dispatch); YIELD fibers chain to
 *   DONE through the batch; FIFO dequeue order holds; same-capability
 *   {@code throwTo} to a BLOCKED waiter delivers and unlinks; a deferred
 *   cross-capability migration still settles and the fiber stays
 *   dispatchable; multi-capability wakes still take the message fallback.
 *   <li>Negative ({@code -}): a stale wake token is a pure no-op (refused
 *   and counted, fiber stays BLOCKED); a null wake target throws {@code
 *   NullPointerException}; a bad {@code capId} throws {@code
 *   IllegalArgumentException}; DONE fibers refuse requeue.
 * </ul>
 */
public final class SchedQuietStepFusionCheck {
  private SchedQuietStepFusionCheck() {}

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

  /** Whether the fused dispatch is reachable (same gate as production). */
  private static final boolean FUSED =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Miniature dispatcher scope: bound carrier, drained on close. */
  private static final class Pump implements AutoCloseable {
    final Scheduler sched;
    final Capability cap;

    Pump() {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(1);
      sched.bindCarrier(0);
      cap = sched.caps.get(0);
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
        check("sched-quiet-fusion:pump-close", false, e.toString());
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

  private static void parkTake(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    int st = mv.take(w);
    qcheck("sched-quiet-fusion:park", st == Abi.BLOCK && w.blockedOn == mv, "st=" + st);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park");
    }
    p.sched.block(w);
  }

  /** Token-ring worker: forwards the handoff value, re-parks, BLOCKs. */
  private static final class RingWorker extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "sched-quiet-fusion-ring", 0, 0, 0, 0);
    final MVar inbox;
    final MVar outbox;
    int hops;

    RingWorker(MVar inbox, MVar outbox) {
      this.inbox = inbox;
      this.outbox = outbox;
    }

    @Override
    public int run(int label, Fiber f) {
      Object v = f.readHandoffRef(0);
      f.r[1] = Integer.valueOf(((Integer) v).intValue() + 1);
      int ps = outbox.put(f);
      if (ps != Abi.CONTINUE) {
        return ps;
      }
      int ts = inbox.take(f);
      if (ts == Abi.CONTINUE) {
        return Abi.CONTINUE;
      }
      hops++;
      return ts;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** YIELD-ing body: returns YIELD {@code n} times, then DONE. */
  private static final class YieldCode extends Code {
    private final Info self =
        Info.block(this, 0, Abi.RETURN_POINT, "sched-quiet-fusion-yield", 0, 0, 0, 0);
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

  /**
   * Builds a parked {@code k}-MVar ring, seeds it, and returns the workers.
   * The caller drives the scheduler; each hop is one dispatched worker.
   */
  private static Fiber[] seedRing(Pump p, int k, int seed, RingWorker[] codes) {
    MVar[] ring = new MVar[k];
    for (int i = 0; i < k; i++) {
      ring[i] = new MVar();
    }
    Fiber[] ws = new Fiber[k];
    for (int i = 0; i < k; i++) {
      codes[i] = new RingWorker(ring[i], ring[(i + 1) % k]);
      ws[i] = p.sched.newFiber(0);
      ws[i].pushInfo(Stop.frame(0, 1));
      ws[i].next = codes[i].info(0);
      ws[i].mount(p.cap);
      parkTake(p, ws[i], ring[i]);
    }
    p.cap.dispatchingFiber = null;
    Fiber main = p.sched.newFiber(0);
    main.mount(p.cap);
    p.cap.dispatchingFiber = main;
    main.r[1] = Integer.valueOf(seed);
    int pst = ring[0].put(main);
    qcheck("sched-quiet-fusion:seed", pst == Abi.CONTINUE, "st=" + pst);
    if (pst != Abi.CONTINUE) {
      throw new IllegalStateException("seed put failed");
    }
    p.cap.dispatchingFiber = null;
    p.sched.block(main);
    return ws;
  }

  private static int ringHops(RingWorker[] codes) {
    int n = 0;
    for (RingWorker c : codes) {
      n += c.hops;
    }
    return n;
  }

  // ------------------------------------------------------- regression: batching

  /**
   * A quiet {@code BLOCK} ring batches ({@code ran > 1}) exactly when the
   * fused dispatch is reachable; the traced default tree stays slow ({@code
   * ran <= 1}). Fails before the slice in untraced non-fast-runtime mode.
   */
  private static void checkBatchUptake() {
    try (Pump p = new Pump()) {
      int k = 4;
      RingWorker[] codes = new RingWorker[k];
      Fiber[] ws = seedRing(p, k, 5, codes);
      // Prime one step so the ingress tick leaves the cadence boundary.
      qcheck("sched-quiet-fusion:prime", p.sched.stepCapability(0), "idle on prime");
      int ran = p.sched.stepCapabilityBatch(0, null, false, 16);
      if (FUSED) {
        check("sched-quiet-fusion:batches", ran > 1, "ran=" + ran);
      } else {
        check("sched-quiet-fusion:slow", ran <= 1, "ran=" + ran);
      }
      // The ring still turns exactly afterwards on either path.
      int target = ringHops(codes) + 32;
      int guard = 0;
      while (ringHops(codes) < target && guard++ < 1000) {
        if (!p.sched.stepCapability(0)) {
          break;
        }
      }
      check("sched-quiet-fusion:turns", ringHops(codes) == target,
          "hops=" + ringHops(codes));
      // Exactness: every hop forwarded seed by one.
      int best = Integer.MIN_VALUE;
      for (Fiber w : ws) {
        Object v = w.readHandoffRef(0);
        if (v instanceof Integer iv && iv > best) {
          best = iv;
        }
      }
      check("sched-quiet-fusion:max-handoff", best == 5 + ringHops(codes),
          "best=" + best + " hops=" + ringHops(codes));
    } catch (Throwable t) {
      check("sched-quiet-fusion:batch-ran", false, t.toString());
    }
  }

  /**
   * Fused cadence ingress (See Note [Fused Cadence Ingress] in {@link
   * Scheduler}): batch entries landing exactly on the 64-tick ingress
   * boundary serve the ingress inline and keep chaining when it raises
   * nothing, instead of round-tripping through the slow step. Fails before
   * the slice in untraced modes (the boundary always falls back, so the
   * counter stays zero); the traced default tree keeps the exact slow path
   * (counter stays zero there too). An empty queue at the boundary keeps the
   * exact slow path on every profile.
   */
  private static void checkFusedCadenceIngress() {
    // First-call boundary: with tick 0 the very first batch entry lands on
    // the ingress boundary. The fused path serves it inline and chains
    // (ran > 1); the pre-slice tree falls back to one slow step (ran == 1).
    try (Pump p = new Pump()) {
      int k = 4;
      RingWorker[] codes = new RingWorker[k];
      seedRing(p, k, 5, codes);
      int ran = p.sched.stepCapabilityBatch(0, null, false, 64);
      if (FUSED) {
        check("sched-quiet-fusion:ingress-first-chains", ran > 1, "ran=" + ran);
      } else {
        check("sched-quiet-fusion:ingress-first-slow", ran <= 1, "ran=" + ran);
      }
    } catch (Throwable t) {
      check("sched-quiet-fusion:ingress-first-ran", false, t.toString());
    }
    try (Pump p = new Pump()) {
      int k = 4;
      RingWorker[] codes = new RingWorker[k];
      Fiber[] ws = seedRing(p, k, 5, codes);
      // Prime one step so the ingress tick leaves the cadence boundary.
      qcheck("sched-quiet-fusion:ingress-prime", p.sched.stepCapability(0), "idle on prime");
      int before = p.sched.fusedCadenceIngress;
      int target = ringHops(codes) + 200;
      int guard = 0;
      while (ringHops(codes) < target && guard++ < 10000) {
        int ran = p.sched.stepCapabilityBatch(0, null, false, 64);
        if (ran <= 0 && !p.sched.stepCapability(0)) {
          break;
        }
      }
      check("sched-quiet-fusion:ingress-turns", ringHops(codes) >= target,
          "hops=" + ringHops(codes));
      int best = Integer.MIN_VALUE;
      for (Fiber w : ws) {
        Object v = w.readHandoffRef(0);
        if (v instanceof Integer iv && iv > best) {
          best = iv;
        }
      }
      check("sched-quiet-fusion:ingress-exact", best == 5 + ringHops(codes),
          "best=" + best + " hops=" + ringHops(codes));
      if (FUSED) {
        check("sched-quiet-fusion:fused-ingress",
            p.sched.fusedCadenceIngress > before,
            "count=" + p.sched.fusedCadenceIngress);
      } else {
        check("sched-quiet-fusion:ingress-slow",
            p.sched.fusedCadenceIngress == before,
            "count=" + p.sched.fusedCadenceIngress);
      }
    } catch (Throwable t) {
      check("sched-quiet-fusion:ingress-ran", false, t.toString());
    }
    // An empty queue at the boundary keeps the exact slow path (no fused
    // ingress served) on every profile.
    try (Pump p = new Pump()) {
      int before = p.sched.fusedCadenceIngress;
      int ran = p.sched.stepCapabilityBatch(0, null, false, 16);
      check("sched-quiet-fusion:ingress-idle", ran == 0 && p.sched.fusedCadenceIngress == before,
          "ran=" + ran + " count=" + p.sched.fusedCadenceIngress);
    } catch (Throwable t) {
      check("sched-quiet-fusion:ingress-idle-ran", false, t.toString());
    }
  }

  // ------------------------------------------------------- positive: exact ring

  /** The token ring moves the exact counter with empty cells, both modes. */
  private static void checkRingExact() {
    try (Pump p = new Pump()) {
      int k = 4;
      int seed = 17;
      int hops = 200;
      RingWorker[] codes = new RingWorker[k];
      Fiber[] ws = seedRing(p, k, seed, codes);
      int guard = 0;
      while (ringHops(codes) < hops && guard++ < 10000) {
        if (!p.sched.stepCapability(0)) {
          break;
        }
      }
      check("sched-quiet-fusion:ring-hops", ringHops(codes) == hops,
          "hops=" + ringHops(codes));
      int best = Integer.MIN_VALUE;
      for (Fiber w : ws) {
        Object v = w.readHandoffRef(0);
        if (v instanceof Integer iv && iv > best) {
          best = iv;
        }
      }
      check("sched-quiet-fusion:ring-final", best == seed + hops,
          "best=" + best);
      p.cap.dispatchingFiber = null;
      check("sched-quiet-fusion:ring-quiet", p.cap.inbox.isEmpty(),
          "inbox=" + p.cap.inbox.size());
    } catch (Throwable t) {
      check("sched-quiet-fusion:ring-ran", false, t.toString());
    }
  }

  /** YIELD fibers chain to DONE through the batch in both modes. */
  private static void checkYieldChaining() {
    try (Pump p = new Pump()) {
      Fiber a = p.sched.newFiber(0);
      Fiber b = p.sched.newFiber(0);
      YieldCode ya = new YieldCode(3);
      YieldCode yb = new YieldCode(5);
      a.next = ya.info(0);
      b.next = yb.info(0);
      int guard = 0;
      while ((a.state != FiberState.DONE || b.state != FiberState.DONE) && guard++ < 100) {
        p.sched.stepCapabilityBatch(0, null, false, 16);
      }
      check("sched-quiet-fusion:yield-done",
          a.state == FiberState.DONE && b.state == FiberState.DONE,
          "a=" + a.state + " b=" + b.state);
      check("sched-quiet-fusion:yield-count", ya.yieldsLeft == -1 && yb.yieldsLeft == -1,
          "ya=" + ya.yieldsLeft + " yb=" + yb.yieldsLeft);
    } catch (Throwable t) {
      check("sched-quiet-fusion:yield-ran", false, t.toString());
    }
  }

  /** FIFO dequeue order is preserved on either dispatch path. */
  private static void checkFifoOrder() {
    try (Pump p = new Pump()) {
      Fiber f1 = p.sched.newFiber(0);
      Fiber f2 = p.sched.newFiber(0);
      Fiber f3 = p.sched.newFiber(0);
      check("sched-quiet-fusion:fifo",
          p.sched.takeNext(p.cap) == f1
              && p.sched.takeNext(p.cap) == f2
              && p.sched.takeNext(p.cap) == f3
              && p.sched.takeNext(p.cap) == null,
          "dequeue order drifted");
    } catch (Throwable t) {
      check("sched-quiet-fusion:fifo-ran", false, t.toString());
    }
  }

  /** Same-capability throwTo to a BLOCKED waiter still delivers + unlinks. */
  private static void checkThrowToDelivers() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      int st = mv.take(w);
      qcheck("sched-quiet-fusion:throwto-park", st == Abi.BLOCK && w.blockedOn == mv, "st=" + st);
      if (st != Abi.BLOCK) {
        return;
      }
      Fiber sender = parkedFiber(p);
      String res = p.sched.throwTo(sender, w,
          new HsException(HsException.USER, "sched-quiet-fusion-throw"));
      check("sched-quiet-fusion:throwto-delivered", "delivered".equals(res), "res=" + res);
      check("sched-quiet-fusion:throwto-unlinked",
          mv.waiters() == 0 && w.blockedOn == null, "waiters=" + mv.waiters());
      check("sched-quiet-fusion:throwto-ready", w.state == FiberState.READY, "" + w.state);
    } catch (Throwable t) {
      check("sched-quiet-fusion:throwto-ran", false, t.toString());
    }
  }

  /** A deferred cross-capability migration still settles; fiber dispatchable. */
  private static void checkMigrationSettles() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(2);
    try {
      s.bindCarrier(0);
      Capability c0 = s.caps.get(0);
      Capability c1 = s.caps.get(1);
      Fiber f = s.newFiber(0);
      OwnerActivity act = s.beginOwnerActivity(c0);
      boolean normal = false;
      try {
        s.migrate(f, 1);
        normal = true;
      } finally {
        if (normal) {
          act.markNormal();
        }
        act.close();
      }
      check("sched-quiet-fusion:migrate-cap", f.capId == 1, "capId=" + f.capId);
      Fiber got = s.takeNext(c1);
      check("sched-quiet-fusion:migrate-dispatchable", got == f, "got=" + got);
      if (got == f) {
        s.block(f);
      }
      s.unbindCarrier(0);
    } catch (Throwable t) {
      check("sched-quiet-fusion:migrate-ran", false, t.toString());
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
      qcheck("sched-quiet-fusion:multicap-park", st == Abi.BLOCK && w.blockedOn == mv, "st=" + st);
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
      qcheck("sched-quiet-fusion:multicap-put", pst == Abi.CONTINUE, "st=" + pst);
      check("sched-quiet-fusion:multicap-fallback",
          w.state == FiberState.BLOCKED && !c0.inbox.isEmpty(),
          "state=" + w.state + " inbox=" + c0.inbox.size());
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

  /** A stale wake token is a pure no-op (refused + counted, still BLOCKED). */
  private static void checkStaleWakeNoop() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = parkedFiber(p);
      parkTake(p, w, mv);
      int before = p.sched.staleWakeRefused;
      p.sched.postHandoffWakeLocked(w, new Object());
      check("sched-quiet-fusion:stale-fallback",
          w.state == FiberState.BLOCKED && !p.cap.inbox.isEmpty(),
          "state=" + w.state + " inbox=" + p.cap.inbox.size());
      p.cap.dispatchingFiber = null;
      p.sched.drainOwnerInbox(p.cap);
      check("sched-quiet-fusion:stale-noop",
          w.state == FiberState.BLOCKED && w.blockedOn == mv
              && p.sched.staleWakeRefused == before + 1,
          "state=" + w.state + " refused=" + p.sched.staleWakeRefused);
      mv.cancel(w);
    } catch (Throwable t) {
      check("sched-quiet-fusion:stale-ran", false, t.toString());
    }
  }

  private static void checkRefusalShapes() {
    try (Pump p = new Pump()) {
      try {
        p.sched.postHandoffWakeLocked(null, new Object());
        check("sched-quiet-fusion:neg-null", false, "no throw");
      } catch (NullPointerException e) {
        check("sched-quiet-fusion:neg-null", true, "");
      }
      try {
        Fiber f = p.sched.newFiber(0);
        f.capId = 99;
        p.sched.postHandoffWakeLocked(f, new Object());
        check("sched-quiet-fusion:neg-cap", false, "no throw");
      } catch (IllegalArgumentException e) {
        check("sched-quiet-fusion:neg-cap", true, "");
      }
      Fiber f = p.sched.newFiber(0);
      f.state = FiberState.DONE;
      check("sched-quiet-fusion:neg-done", !p.sched.ready(f), "DONE requeued");
      p.sched.block(f);
    } catch (Throwable t) {
      check("sched-quiet-fusion:neg-ran", false, t.toString());
    }
  }

  public static int run() {
    failures = 0;
    quietOk = 0;
    try {
      checkBatchUptake();
      checkFusedCadenceIngress();
    } catch (Throwable t) {
      check("sched-quiet-fusion:batch-ran", false, t.toString());
    }
    try {
      checkRingExact();
      checkYieldChaining();
      checkFifoOrder();
    } catch (Throwable t) {
      check("sched-quiet-fusion:chain-ran", false, t.toString());
    }
    try {
      checkThrowToDelivers();
      checkMigrationSettles();
      checkMultiCapFallback();
    } catch (Throwable t) {
      check("sched-quiet-fusion:safety-ran", false, t.toString());
    }
    try {
      checkStaleWakeNoop();
      checkRefusalShapes();
    } catch (Throwable t) {
      check("sched-quiet-fusion:negative-ran", false, t.toString());
    }
    return failures;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
    System.out.println("ok sched-quiet-fusion:quiet-steps " + quietOk);
    System.out.println("sched-quiet-step-fusion-cases ok");
  }
}
