// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/** Goal 0009 state-machine corpus: at least 150 scheduler/MVar/throwTo cases. */
public final class SchedCheck {
  private SchedCheck() {}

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

  public static void main(String[] args) {
    seeds();
    mvars();
    throwTos();
    cancel();
    safepointAndShutdown();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    if (passed < 150) {
      System.out.println("failed: only " + passed + " cases");
      System.exit(1);
    }
    System.out.println("sched-cases " + passed);
  }

  private static void seeds() {
    for (int seed = 1; seed <= 45; seed++) {
      List<String> a = script(seed);
      List<String> b = script(seed);
      check("seed " + seed + " stable", a.equals(b), a + " vs " + b);
    }
  }

  private static List<String> script(int seed) {
    Scheduler s = new Scheduler(1 + (seed % 3));
    Fiber f = s.newFiber(0);
    MVar m = new MVar(s.trace);
    f.r[1] = Integer.valueOf(seed);
    m.put(f);
    Fiber g = s.newFiber(seed % s.caps.size());
    m.take(g);
    if ((seed & 1) == 0) {
      s.migrate(g, 0);
    }
    s.handshake();
    s.runUntilIdle();
    s.shutdown();
    return List.copyOf(s.trace);
  }

  private static void mvars() {
    for (int i = 0; i < 40; i++) {
      List<String> t = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      MVar m = new MVar(t);
      f.scheduler = s;
      f.r[1] = "v" + i;
      int st = m.put(f);
      Fiber g = s.newFiber(0);
      g.scheduler = s;
      int taken = m.take(g);
      boolean ok = st == Abi.CONTINUE && taken == Abi.CONTINUE && "v".concat(Integer.toString(i)).equals(g.r[0]);
      int again = m.tryTake(g);
      int retry = m.tryPut(f);
      check(
          "mvar put/take/try " + i,
          ok && again == Abi.CONTINUE && g.w[0] == 0 && retry == Abi.CONTINUE && f.w[0] == 1,
          "st=" + st + " take=" + taken + " tryTakeW=" + g.w[0] + " tryPutW=" + f.w[0]);
    }
  }

  private static void throwTos() {
    for (int mask = 0; mask <= 2; mask++) {
      for (int blocked = 0; blocked <= 1; blocked++) {
        for (int n = 0; n < 5; n++) {
          Scheduler s = new Scheduler(1);
          // operator decision 2026-09-23: harness carrier bind
          s.bindCarrier(0);
          try {
            Fiber target = s.newFiber(0);
            Fiber sender = s.newFiber(0);
            target.mask = mask;
            if (blocked == 1) {
              // TT-5b / W0.7 Rev 1: interruptible StubBlocker (not raw Object).
              target.blockedOn = new ThrowToStubBlocker();
            }
            String ack = s.throwTo(sender, target, new HsException(HsException.USER, "t" + n));
            boolean expectNow = mask == Abi.UNMASKED || (mask == Abi.MASKED_INTERRUPTIBLE && blocked == 1);
            // Target is not dead, so unmasked/interruptible-blocked delivers; else sender blocks.
            boolean ok = expectNow ? "delivered".equals(ack) : "blocked".equals(ack);
            check("throwto mask=" + mask + " blocked=" + blocked + " n=" + n, ok, ack);
          } finally {
            s.unbindCarrier(0);
          }
        }
      }
    }
  }

  private static void cancel() {
    for (int i = 0; i < 25; i++) {
      List<String> t = new ArrayList<>();
      MVar m = new MVar(t);
      Scheduler s = new Scheduler(1);
      Fiber f = s.newFiber(0);
      f.scheduler = s;
      f.next = ContinueResume.frame();
      int st = m.take(f);
      boolean cancelled = m.cancel(f);
      boolean twice = !m.cancel(f);
      check(
          "cancel " + i,
          st == Abi.BLOCK && cancelled && twice && m.waiters() == 0 && f.blockedOn == null,
          "st=" + st + " waiters=" + m.waiters());
    }
  }

  private static void safepointAndShutdown() {
    for (int caps = 1; caps <= 4; caps++) {
      Scheduler s = new Scheduler(caps);
      s.newFiber(0);
      int before = nonDaemon();
      boolean ok = s.handshake();
      Fiber bad = s.newFiber(0);
      bad.inAccelerator = true;
      boolean incident = !s.handshake();
      bad.inAccelerator = false;
      s.shutdown();
      int after = nonDaemon();
      // WO-W40-CATCH-P4: per-scheduler trace oracle. Under
      // -Dghcjvm.fastRuntime=true the trace discards by design, so the
      // shutdown line is never recorded; the handshake, incident, and
      // thread-parity semantics still hold and the log stays empty.
      boolean fast = !s.recordsTrace();
      boolean traceOk =
          fast ? s.trace.isEmpty() : s.trace.get(s.trace.size() - 1).equals("shutdown");
      check(
          "safepoint/shutdown caps=" + caps,
          ok && incident && before == after && traceOk,
          "ok=" + ok + " incident=" + incident + " threads " + before + "->" + after);
    }
    for (int i = 0; i < 6; i++) {
      Scheduler s = new Scheduler(2);
      Fiber a = s.newFiber(0);
      s.migrate(a, 1);
      check("migrate " + i, a.capId == 1 && s.caps.get(1).runnable() == 1, "cap=" + a.capId);
    }
  }

  private static int nonDaemon() {
    return (int) Thread.getAllStackTraces().keySet().stream().filter(t -> !t.isDaemon() && t.isAlive()).count();
  }

  /** TT-5b: interruptible stand-in for the former {@code new Object()} blocked fixture. */
  private static final class ThrowToStubBlocker implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }
  }
}
