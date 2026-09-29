// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * W1.7-R3 R3-4: entering a thunk whose payload is an {@link ApStack} must
 * claim the thunk (CAS to {@link Thunk#BLACKHOLE} with owner, GHC
 * {@code Apply.cmm:686-698}), so two fibers cannot run its frames twice.
 * Second entrants park; the resumed computation runs exactly once; every
 * fiber shares the published value.
 *
 * <p>Three cases: a deterministic single-threaded double entry (the second
 * {@code enter} must park, not push a second UPDATE frame), a bounded
 * two-thread race (barrier-aligned carriers, fresh packaged thunk per
 * trial), and the two claim edge paths (reserve-failure un-claim, stale
 * snapshot restore). On the pre-claim code the second entrant runs the
 * frames too (double execution or {@code "ApStack entered twice"} fault).
 *
 * <p>Bounded and seed-free: fixed trial count, no randomness, no
 * wall-clock dependence for correctness (join timeouts are fail-safe).
 */
public final class BlackholeApStackRaceCheck {
  private BlackholeApStackRaceCheck() {}

  /** Race trials; each packages one fresh suspended pair. */
  private static final int TRIALS = 50;
  /** Fail-safe per-trial racer join bound, millis. */
  private static final long JOIN_MILLIS = 30000L;

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    Scheduler s = new Scheduler(2);
    try {
      deterministicDoubleEntry(s);
      twoCarrierRace(s);
      edgePaths(s);
    } finally {
      for (int c = 0; c < 2; c++) {
        try {
          s.unbindCarrier(c);
        } catch (IllegalStateException ignored) {
          // Never bound; Dispatcher-only path like the BH-6 check.
        }
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("blackhole-apstack-race-cases " + passed);
  }

  private static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    f.yieldToScheduler = false;
    return f;
  }

  /** Race fiber: scheduler-detached, so wakes apply synchronously. */
  private static Fiber raceFiber(Scheduler s, int cap, Thunk t) {
    Fiber f = newUnqueued(s, cap);
    f.scheduler = null;
    f.next = new EnterThunk(t).entry();
    return f;
  }

  private static Con con42() {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {42}, new Object[0]);
  }

  /** One packaged outer/inner pair with a counting continuation. */
  private static final class Pack {
    Con value;
    Thunk t1;
    Thunk t2;
    CountingK k;
  }

  /**
   * BH-6 setup (single trial): catch, UPD T2, K, UPD T1, then async
   * delivery packages two ApStacks. Returns null when setup fails.
   */
  private static Pack pack(Scheduler s, String tag) {
    Pack p = new Pack();
    p.value = con42();
    ConstBody innerBody = new ConstBody(p.value);
    p.t1 = new Thunk(innerBody.entry());
    p.t2 = new Thunk(new ConstBody(con42()).entry());
    if (!p.t1.tryClaimForTest() || !p.t2.tryClaimForTest()) {
      check(tag + ": claim", false, "claim failed");
      return null;
    }
    Fiber f = newUnqueued(s, 0);
    f.mask = Abi.UNMASKED;
    TakesException handler = new TakesException();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "h", 0, 0, 0, 0);
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    p.t2.installUpdateFrameForTest(f);
    p.k = new CountingK(p.value);
    if (!f.reserve(0, 1)) {
      check(tag + ": K reserve", false, String.valueOf(f.faultMessage()));
      return null;
    }
    f.pushInfo(p.k.entry());
    p.t1.installUpdateFrameForTest(f);
    f.next = innerBody.entry();
    f.asyncHarness.throwTo(f, new HsException(HsException.USER, "r3-4"), "r3-4");
    int st = Dispatcher.run(f);
    boolean packaged = p.t1.stateAcquire() == Thunk.INDIRECTION
        && p.t1.payload() instanceof ApStack
        && p.t2.stateAcquire() == Thunk.INDIRECTION
        && p.t2.payload() instanceof ApStack;
    if (!(packaged && handler.saw && st == Abi.DONE)) {
      check(tag + ": package", false,
          "st=" + st + " saw=" + handler.saw + " t1=" + p.t1.stateAcquire()
              + " t2=" + p.t2.stateAcquire() + " fault=" + f.faultMessage());
      return null;
    }
    return p;
  }

  /** Deterministic double entry on one thread: the loser must park. */
  private static void deterministicDoubleEntry(Scheduler s) {
    Pack p = pack(s, "apstack-race: sequential");
    if (p == null) {
      return;
    }
    Fiber a = raceFiber(s, 0, p.t2);
    Fiber b = raceFiber(s, 1, p.t2);
    int stA = p.t2.enter(a);
    check("apstack-race: first entry claims the thunk",
        stA == Abi.CONTINUE && p.t2.stateAcquire() == Thunk.BLACKHOLE,
        "stA=" + stA + " state=" + p.t2.stateAcquire());
    int stB = p.t2.enter(b);
    check("apstack-race: second entry parks instead of running frames",
        stB == Abi.BLOCK && b.blockedOn == p.t2 && b.next == ReEnter.frame(),
        "stB=" + stB + " blockedOn=" + b.blockedOn + " next=" + b.next);
    int runA = Dispatcher.run(a);
    check("apstack-race: sequential winner completes with the value",
        runA == Abi.DONE && a.r[0] == p.value && a.faultMessage() == null,
        "st=" + runA + " r0=" + a.r[0] + " fault=" + a.faultMessage());
    // A loser still BLOCKED here was never woken: fail precisely instead
    // of re-running an unwoken fiber into the park-state fail-fast.
    if (b.state == FiberState.BLOCKED) {
      check("apstack-race: sequential loser woken", false, "never woken");
    } else {
      int runB = Dispatcher.run(b);
      check("apstack-race: sequential loser shares after wake",
          runB == Abi.DONE && b.r[0] == p.value && b.faultMessage() == null,
          "st=" + runB + " r0=" + b.r[0] + " fault=" + b.faultMessage());
    }
    check("apstack-race: sequential frames ran exactly once",
        p.k.count.get() == 1, "runs=" + p.k.count.get());
  }

  /** Bounded two-thread race: barrier-aligned entry per trial. */
  private static void twoCarrierRace(Scheduler s) throws Exception {
    int completed = 0;
    int collisions = 0;
    for (int trial = 0; trial < TRIALS; trial++) {
      Pack p = pack(s, "apstack-race: trial " + trial);
      if (p == null) {
        return;
      }
      CyclicBarrier gate = new CyclicBarrier(2);
      Racer r0 = new Racer(raceFiber(s, 0, p.t2), gate);
      Racer r1 = new Racer(raceFiber(s, 1, p.t2), gate);
      Thread t0 = new Thread(r0, "apstack-race-0");
      Thread t1 = new Thread(r1, "apstack-race-1");
      t0.setDaemon(true);
      t1.setDaemon(true);
      t0.start();
      t1.start();
      t0.join(JOIN_MILLIS);
      t1.join(JOIN_MILLIS);
      if (t0.isAlive() || t1.isAlive()) {
        check("apstack-race: trial " + trial + " racers finish", false, "stuck racer");
        return;
      }
      if (r0.error != null || r1.error != null) {
        check("apstack-race: trial " + trial + " racers finish", false,
            "errors: " + r0.error + " / " + r1.error);
        return;
      }
      if (r0.fiber.faultMessage() != null || r1.fiber.faultMessage() != null) {
        check("apstack-race: trial " + trial + " no fault", false,
            "faults: " + r0.fiber.faultMessage() + " / " + r1.fiber.faultMessage());
        return;
      }
      // Reap: DONE must hold the value; one BLOCK means that racer lost
      // the claim and parked — re-run it after the winner's publish.
      int blocks = 0;
      for (Racer r : new Racer[] {r0, r1}) {
        int st = r.status;
        if (st == Abi.BLOCK) {
          blocks++;
          if (r.fiber.state == FiberState.BLOCKED) {
            check("apstack-race: trial " + trial + " loser woken", false,
                "never woken");
            return;
          }
          st = Dispatcher.run(r.fiber);
        }
        if (!(st == Abi.DONE && r.fiber.r[0] == p.value)) {
          check("apstack-race: trial " + trial + " shares the value", false,
              "st=" + st + " r0=" + r.fiber.r[0]);
          return;
        }
      }
      if (blocks > 0) {
        collisions++;
      }
      if (p.k.count.get() != 1) {
        check("apstack-race: trial " + trial + " frames ran once", false,
            "runs=" + p.k.count.get());
        return;
      }
      completed++;
    }
    check("apstack-race: all trials share the value", completed == TRIALS,
        "completed=" + completed);
    check("apstack-race: race was exercised", collisions > 0,
        "collisions=" + collisions + " of " + TRIALS);
  }

  /** Claim edge paths: reserve-failure un-claim and ABA restore. */
  private static void edgePaths(Scheduler s) throws Exception {
    Pack p = pack(s, "apstack-race: edges");
    if (p == null) {
      return;
    }
    Object ap = p.t2.payload();
    // Fill a tiny fiber so the UPDATE-frame reserve fails after the claim.
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4, false);
    f.state = FiberState.RUNNING;
    f.pushInfo(Stop.frame(0, 0));
    f.pushR("junk");
    f.pushR("junk");
    int st = p.t2.enter(f);
    boolean overflow = st == Abi.RAISE && f.raised != null
        && HsException.STACK_OVERFLOW.equals(f.raised.tag());
    check("apstack-race: reserve failure raises overflow",
        overflow, "st=" + st + " raised=" + f.raised);
    check("apstack-race: reserve failure un-claims the suspension",
        p.t2.stateAcquire() == Thunk.INDIRECTION && p.t2.payload() == ap,
        "state=" + p.t2.stateAcquire());
    // A fresh fiber completes the restored suspension.
    Fiber g = raceFiber(s, 0, p.t2);
    int runG = Dispatcher.run(g);
    check("apstack-race: restored suspension completes",
        runG == Abi.DONE && g.r[0] == p.value && g.faultMessage() == null,
        "st=" + runG + " r0=" + g.r[0] + " fault=" + g.faultMessage());
    // ABA-restore logic via reflection (no production hook): drive the
    // private indirectee entry with a stale ApStack snapshot now that the
    // thunk completed. Must restore the value and retry, not run frames.
    ApStack stale = (ApStack) ap;
    java.lang.reflect.Method entry = Thunk.class.getDeclaredMethod(
        "enterIndirectee", Fiber.class, Object.class);
    entry.setAccessible(true);
    Fiber h = raceFiber(s, 1, p.t2);
    int aba = (int) entry.invoke(p.t2, h, stale);
    check("apstack-race: stale snapshot restores and retries",
        aba == Abi.ENTER && h.r[0] == p.t2
            && p.t2.stateAcquire() == Thunk.INDIRECTION
            && p.t2.payload() == p.value,
        "st=" + aba + " state=" + p.t2.stateAcquire());
  }

  private static final class Racer implements Runnable {
    final Fiber fiber;
    final CyclicBarrier gate;
    volatile int status = -1;
    volatile String error;

    Racer(Fiber fiber, CyclicBarrier gate) {
      this.fiber = fiber;
      this.gate = gate;
    }

    @Override
    public void run() {
      try {
        gate.await();
        status = Dispatcher.run(fiber);
      } catch (Exception e) {
        error = e.toString();
      }
    }
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "const-thunk");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class TakesException extends Code {
    Info self;
    boolean saw;

    @Override
    public int run(int label, Fiber f) {
      saw = !(f.r[0] instanceof HsException);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Continuation that counts executions and passes the value through. */
  private static final class CountingK extends Code {
    private final Con expect;
    private final Info self;
    final AtomicInteger count = new AtomicInteger();

    CountingK(Con expect) {
      this.expect = expect;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "kcount", 0, 1, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      count.incrementAndGet();
      if (f.r[0] != expect) {
        return f.fault("K got non-value r0=" + f.r[0]);
      }
      f.popR();
      f.r[0] = expect;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }
}
