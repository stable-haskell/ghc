// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * MVar backoff-counters probe: contended strict-alternation ping-pong and the
 * uncontended flat-word path measured through {@link RtsCounters} (enabled by
 * {@code -Dghcjvm.rts.counters=true}; silent otherwise).
 *
 * <p>Behavioral legs (run in both modes): uncontended put/take round-trips
 * complete inline with exact values and zero parks; the ping-pong twin moves
 * an exact integer through two MVars with {@code parks - wakes == 1} (every
 * wake resolves exactly one park; exactly one waiter stays parked at the end
 * — no lost wakeup, no stray wake, INV-RTS-002); the waiter census is steady
 * after warmup (Fiber-embedded reuse, zero per-hop allocation); empty-cell
 * misses and unknown-fiber cancels fail closed.
 *
 * <p>No timing assertions and no benchmark, symbol, or workload identity on
 * any path (INV-QUAL-006): every hook is structural (park/wake outcome,
 * waiter census, exact payload values). Counters are read via the single
 * deterministic {@link RtsCounters#reportJson} rendering.
 */
public final class MVarBackoffCountersCheck {
  private MVarBackoffCountersCheck() {}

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
        check("mvar-backoff:pump-close", false, e.toString());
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

  private static Fiber dispatch(Pump p, Fiber expect) {
    Fiber f = p.sched.takeNext(p.cap);
    qcheck("mvar-backoff:dispatch", f == expect, "got=" + (f == null ? "null" : f.id));
    if (f != expect) {
      throw new IllegalStateException("dispatch mismatch");
    }
    f.state = FiberState.RUNNING;
    p.cap.dispatchingFiber = f;
    return f;
  }

  private static int handoffValue(Fiber f) {
    Object v = f.readHandoffRef(0);
    if (v instanceof Integer i) {
      return i.intValue();
    }
    check("mvar-backoff:handoff-type", false, String.valueOf(v));
    throw new IllegalStateException("non-integer handoff: " + v);
  }

  private static void putStep(Pump p, Fiber w, MVar mv, int v) {
    p.cap.dispatchingFiber = w;
    w.r[1] = Integer.valueOf(v);
    int st = mv.put(w);
    qcheck("mvar-backoff:put", st == Abi.CONTINUE, "v=" + v);
    if (st != Abi.CONTINUE) {
      throw new IllegalStateException("put failed");
    }
    qcheck("mvar-backoff:inbox-quiet", p.cap.inbox.isEmpty(), "fallback allocated on hot path");
  }

  private static void parkStep(Pump p, Fiber w, MVar mv) {
    p.cap.dispatchingFiber = w;
    int st = mv.take(w);
    qcheck("mvar-backoff:park", st == Abi.BLOCK && w.blockedOn == mv, "state=" + w.state);
    if (st != Abi.BLOCK) {
      throw new IllegalStateException("take did not park");
    }
  }

  /** Uncontended flat-word round-trips: inline, exact, zero parks/wakes. */
  private static void checkUncontended() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      RtsCounters.resetForTest();
      long parks0 = parkCount();
      long wakes0 = wakeCount();
      for (int i = 1; i <= 200; i++) {
        w.r[1] = Integer.valueOf(i);
        qcheck("mvar-backoff:uncontended-put", mv.put(w) == Abi.CONTINUE, "i=" + i);
        int st = mv.take(w);
        qcheck("mvar-backoff:uncontended-take", st == Abi.CONTINUE, "i=" + i);
        qcheck("mvar-backoff:uncontended-value",
            Integer.valueOf(i).equals(w.r[0]), "i=" + i + " got=" + w.r[0]);
      }
      check("mvar-backoff:uncontended-empty", mv.isEmpty() && mv.waiters() == 0, "");
      if (RtsCounters.ENABLED) {
        check("mvar-backoff:uncontended-no-park", parkCount() == parks0,
            "parks moved on the flat word");
        check("mvar-backoff:uncontended-no-wake", wakeCount() == wakes0,
            "wakes moved on the flat word");
      } else {
        System.out.println("ok mvar-backoff:uncontended-counts-skipped-no-counters");
      }
      check("mvar-backoff:uncontended-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  /**
   * Strict-alternation ping-pong twin: {@code W1: take(a); put(b, v+1)}
   * alternates with {@code W2: take(b); put(a, v+1)}. Exact final value plus
   * the fairness invariant {@code parks - wakes == 1}.
   */
  private static void checkPingPong(int seed, int rounds) {
    String tag = "mvar-backoff:pong-seed" + seed + "-rounds" + rounds;
    try (Pump p = new Pump()) {
      MVar a = new MVar();
      MVar b = new MVar();
      Fiber w1 = parkedFiber(p);
      Fiber w2 = parkedFiber(p);
      RtsCounters.resetForTest();
      long parks0 = parkCount();
      long wakes0 = wakeCount();
      parkStep(p, w1, a);
      parkStep(p, w2, b);
      long alloc0 = MVar.waiterAllocations();
      putStep(p, p.main, a, seed);
      check(tag + "-seeded", w1.state == FiberState.READY && handoffValue(w1) == seed, "");
      if (w1.state != FiberState.READY) {
        return;
      }
      for (int r = 1; r <= rounds; r++) {
        dispatch(p, w1);
        int v1 = handoffValue(w1);
        putStep(p, w1, b, v1 + 1);
        parkStep(p, w1, a);
        dispatch(p, w2);
        int v2 = handoffValue(w2);
        putStep(p, w2, a, v2 + 1);
        parkStep(p, w2, b);
        int expect = seed + 2 * r;
        qcheck(tag + "-round", handoffValue(w1) == expect, "got=" + handoffValue(w1));
        if (handoffValue(w1) != expect) {
          return;
        }
      }
      int fin = handoffValue(w1);
      check(tag + "-final", fin == seed + 2 * rounds, "got=" + fin);
      check(tag + "-empty", a.isEmpty() && b.isEmpty(), "");
      check(tag + "-waiters", a.waiters() == 0 && b.waiters() == 1,
          "a=" + a.waiters() + " b=" + b.waiters());
      if (RtsCounters.ENABLED) {
        long parks = parkCount() - parks0;
        long wakes = wakeCount() - wakes0;
        check(tag + "-parks-positive", parks == 2L + 2L * rounds, "parks=" + parks);
        check(tag + "-fairness", parks - wakes == 1, "parks=" + parks + " wakes=" + wakes);
      } else {
        System.out.println("ok " + tag + "-counts-skipped-no-counters");
      }
      check(tag + "-no-alloc", MVar.waiterAllocations() == alloc0,
          "waiter nodes grew mid-twin");
      check(tag + "-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  /** Miss and cancel legs fail closed with no counter or queue movement. */
  private static void checkRefusals() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber w = parkedFiber(p);
      p.cap.dispatchingFiber = w;
      // No reset here: the cumulative counters printed at the end must still
      // carry the uncontended + ping-pong evidence above.
      long parks0 = parkCount();
      long wakes0 = wakeCount();
      // Empty tryTake misses with flag 0 and never parks.
      int st = mv.tryTake(w);
      check("mvar-backoff:trytake-miss", st == Abi.CONTINUE && w.w[0] == 0, "w=" + w.w[0]);
      if (RtsCounters.ENABLED) {
        check("mvar-backoff:trytake-no-park", parkCount() == parks0, "");
      } else {
        System.out.println("ok mvar-backoff:trytake-counts-skipped-no-counters");
      }
      check("mvar-backoff:trytake-still-empty", mv.isEmpty(), "");
      // Cancelling a fiber that never waited is LOST, not REMOVED.
      Fiber stranger = parkedFiber(p);
      Object token = new Object();
      check("mvar-backoff:cancel-unknown",
          mv.cancel(stranger, token) == CancelResult.LOST, "");
      if (RtsCounters.ENABLED) {
        check("mvar-backoff:cancel-no-park",
            parkCount() == parks0 && wakeCount() == wakes0, "");
      } else {
        System.out.println("ok mvar-backoff:cancel-counts-skipped-no-counters");
      }
      check("mvar-backoff:refusal-inbox", p.cap.inbox.isEmpty(), "");
    }
  }

  private static long parkCount() {
    return fieldOf("fiberPark");
  }

  private static long wakeCount() {
    return fieldOf("fiberWake");
  }

  /** Read one counter from the deterministic JSON rendering (order-proof). */
  private static long fieldOf(String name) {
    String json = RtsCounters.reportJson();
    String key = "\"" + name + "\":";
    int at = json.indexOf(key);
    if (at < 0) {
      throw new IllegalStateException("no counter " + name + " in " + json);
    }
    int from = at + key.length();
    int to = from;
    while (to < json.length() && Character.isDigit(json.charAt(to))) {
      to++;
    }
    return Long.parseLong(json.substring(from, to));
  }

  public static void main(String[] args) {
    checkUncontended();
    checkPingPong(7, 8);
    checkPingPong(1000, 16);
    checkRefusals();
    System.out.println("ok mvar-backoff:quiet-steps=" + quietOk);
    System.out.println("mvar-backoff-counters-cases done failures=" + failures);
    RtsCounters.printNow();
    if (failures != 0) {
      System.exit(1);
    }
  }
}
