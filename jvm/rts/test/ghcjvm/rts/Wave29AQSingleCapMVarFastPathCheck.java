// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.atomic.AtomicLong;

/**
 * Wave 29AQ single-capability uncontended {@code MVar} fast-path +
 * ping-pong lock-elision check.
 *
 * <p>Verifies the WO-W29AQ targets in pure in-process Java with no
 * wall-clock dependence:
 *
 * <ul>
 *   <li>100,000 uncontended {@code put}/{@code read}/{@code take} rounds
 *       ({@code modifyMVar_} shape: empty-put + full-take) plus an empty
 *       {@code tryTake} probe per round and a null-payload round trip;
 *   <li>10,000 blocking ping-pong rounds over two fibers/MVars on the fused
 *       single-lock wake path (exact token delivery, zero waiter leak, zero
 *       inbox traffic in fast runtime);
 *   <li>multi-waiter FIFO fairness: three parked takers receive three puts
 *       in order;
 *   <li>{@code throwTo} cancellation while parked: token and token-less
 *       unlink each remove the waiter exactly once (a second cancel is LOST)
 *       and the cell stays reusable;
 *   <li>multi-thread contention: 4 OS threads hammer one shared {@code MVar}
 *       via non-blocking ops while single-capability is invalidated, with
 *       exact put/take conservation;
 *   <li>{@code tryTake}/{@code read} parity (empty/full/null) plus the
 *       synchronous fast probes where the runtime is fast.
 * </ul>
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29AQSingleCapMVarFastPathCheck}.
 */
public final class Wave29AQSingleCapMVarFastPathCheck {
  private Wave29AQSingleCapMVarFastPathCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  /** Fast runtime (JVM-level flags), for shape pins that differ there. */
  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static Fiber mounted(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    f.next = ContinueResume.frame();
    f.mountedCap = s.caps.get(cap);
    return f;
  }

  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  private static void drain(Scheduler s) {
    s.caps.get(0).drainInbox();
  }

  private static void unbindQuietly(Scheduler s) {
    for (int cap = 0; cap < s.caps.size(); cap++) {
      try {
        s.unbindCarrier(cap);
      } catch (RuntimeException ignored) {
        // Already unbound.
      }
    }
  }

  public static void main(String[] args) {
    checks = 0;
    failures = 0;
    uncontendedModifyMVar();
    blockingPingPong();
    fifoFairness();
    cancelWhileParked();
    multiThreadContended();
    tryTakeReadParity();
    System.out.println(
        "Wave29AQSingleCapMVarFastPathCheck: " + checks + " passed, " + failures + " failed");
    if (failures != 0) {
      System.exit(1);
    }
  }

  /** 100,000 uncontended take+put rounds ({@code modifyMVar_} shape). */
  private static void uncontendedModifyMVar() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = mounted(s, 0);
      enterRunning(f);
      MVar mv = new MVar();
      int errors = 0;
      for (int i = 0; i < 100_000; i++) {
        Integer v = Integer.valueOf(i);
        f.r[1] = v;
        if (mv.put(f) != Abi.CONTINUE) {
          errors++;
          break;
        }
        if (mv.read(f) != Abi.CONTINUE || f.r[0] != v) {
          errors++;
          break;
        }
        if (mv.take(f) != Abi.CONTINUE || f.r[0] != v) {
          errors++;
          break;
        }
        if (mv.tryTake(f) != Abi.CONTINUE || f.w[0] != 0L) {
          errors++;
          break;
        }
      }
      check("w29aq-uncontended-100k", errors == 0, "errors=" + errors);
      check("w29aq-uncontended-drained", mv.isEmpty() && mv.waiters() == 0,
          "full=" + mv.isFull() + " waiters=" + mv.waiters());
      f.r[1] = null;
      boolean nullOk = mv.put(f) == Abi.CONTINUE && mv.isFull()
          && mv.take(f) == Abi.CONTINUE && f.r[0] == null && mv.isEmpty();
      check("w29aq-uncontended-null-payload", nullOk, "r0=" + f.r[0]);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /** 10,000 blocking ping-pong rounds on the fused single-lock wake path. */
  private static void blockingPingPong() {
    RtsSwitchPoints.resetForTests();
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Scheduler s = new Scheduler(1);
    try {
      int v = pingPong(s, 10_000, 0);
      check("w29aq-pingpong-10k-value", v == 20_000, "v=" + v);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * Strict-alternation ping-pong driven by direct calls (Wave 29AO shape).
   * The carrier/dispatch record simulates in-dispatch execution so the
   * hand-off wake applies through the fused single-lock section; the drain
   * stays a no-op on that path and applies the inbox fallback otherwise.
   */
  private static int pingPong(Scheduler s, int rounds, int seed) {
    Capability cap = s.caps.get(0);
    MVar ma = new MVar();
    MVar mb = new MVar();
    Fiber a = mounted(s, 0);
    Fiber b = mounted(s, 0);
    Fiber seedF = mounted(s, 0);
    Thread self = Thread.currentThread();
    Thread savedCarrier = cap.carrier;
    cap.carrier = self;
    try {
      enterRunning(a);
      if (ma.take(a) != Abi.BLOCK) {
        check("w29aq-pingpong-park-a", false, "state=" + a.state);
        return -1;
      }
      enterRunning(b);
      if (mb.take(b) != Abi.BLOCK) {
        check("w29aq-pingpong-park-b", false, "state=" + b.state);
        return -1;
      }
      enterRunning(seedF);
      seedF.r[1] = Integer.valueOf(seed);
      cap.dispatchingFiber = seedF;
      try {
        if (ma.put(seedF) != Abi.CONTINUE) {
          check("w29aq-pingpong-seed", false, "put failed");
          return -1;
        }
      } finally {
        cap.dispatchingFiber = null;
      }
      drain(s);
      if (a.state != FiberState.READY) {
        check("w29aq-pingpong-seed-handoff", false, "state=" + a.state);
        return -1;
      }
      int v = seed;
      for (int k = 0; k < rounds; k++) {
        enterRunning(a);
        a.r[1] = Integer.valueOf(v + 1);
        cap.dispatchingFiber = a;
        try {
          if (mb.put(a) != Abi.CONTINUE) {
            check("w29aq-pingpong-a-put", false, "k=" + k);
            return -1;
          }
        } finally {
          cap.dispatchingFiber = null;
        }
        drain(s);
        enterRunning(a);
        if (ma.take(a) != Abi.BLOCK) {
          check("w29aq-pingpong-a-retake", false, "k=" + k + " state=" + a.state);
          return -1;
        }
        enterRunning(b);
        b.r[1] = Integer.valueOf(v + 2);
        cap.dispatchingFiber = b;
        try {
          if (ma.put(b) != Abi.CONTINUE) {
            check("w29aq-pingpong-b-put", false, "k=" + k);
            return -1;
          }
        } finally {
          cap.dispatchingFiber = null;
        }
        drain(s);
        if (k + 1 < rounds) {
          enterRunning(b);
          if (mb.take(b) != Abi.BLOCK) {
            check("w29aq-pingpong-b-retake", false, "k=" + k + " state=" + b.state);
            return -1;
          }
        }
        v += 2;
      }
      check("w29aq-pingpong-no-waiter-leak", ma.waiters() == 0 && mb.waiters() == 0,
          "waiters=" + ma.waiters() + "/" + mb.waiters());
      check("w29aq-pingpong-no-inbox", cap.inbox.isEmpty() && !cap.inboxPending,
          "inboxPending=" + cap.inboxPending);
      return v;
    } finally {
      cap.dispatchingFiber = null;
      cap.carrier = savedCarrier;
    }
  }

  /** Three parked takers receive three puts in FIFO order. */
  private static void fifoFairness() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      MVar mv = new MVar();
      Fiber t1 = mounted(s, 0);
      Fiber t2 = mounted(s, 0);
      Fiber t3 = mounted(s, 0);
      enterRunning(t1);
      enterRunning(t2);
      enterRunning(t3);
      boolean parks = mv.take(t1) == Abi.BLOCK
          && mv.take(t2) == Abi.BLOCK
          && mv.take(t3) == Abi.BLOCK;
      check("w29aq-fifo-parks", parks, "t=" + t1.state + "/" + t2.state + "/" + t3.state);
      if (!parks) {
        return;
      }
      Fiber p = mounted(s, 0);
      enterRunning(p);
      p.r[1] = "v1";
      boolean p1 = mv.put(p) == Abi.CONTINUE && "v1".equals(t1.readHandoffRef(0));
      p.r[1] = "v2";
      boolean p2 = mv.put(p) == Abi.CONTINUE && "v2".equals(t2.readHandoffRef(0));
      p.r[1] = "v3";
      boolean p3 = mv.put(p) == Abi.CONTINUE && "v3".equals(t3.readHandoffRef(0));
      check("w29aq-fifo-order", p1 && p2 && p3, "handoff mismatch");
      check("w29aq-fifo-drained", mv.waiters() == 0 && mv.isEmpty(),
          "waiters=" + mv.waiters() + " full=" + mv.isFull());
      p.r[1] = "again";
      boolean reuse = mv.put(p) == Abi.CONTINUE && mv.take(p) == Abi.CONTINUE
          && "again".equals(p.r[0]);
      check("w29aq-fifo-reuse", reuse, "r0=" + p.r[0]);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /** {@code throwTo} cancellation while parked: exact-token unlink. */
  private static void cancelWhileParked() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      MVar mv = new MVar();
      Fiber t = mounted(s, 0);
      enterRunning(t);
      check("w29aq-cancel-park", mv.take(t) == Abi.BLOCK && t.blockedOn == mv,
          "state=" + t.state);
      Object tok = t.waitToken;
      check("w29aq-cancel-token-armed", tok != null, "waitToken=null");
      check("w29aq-cancel-token-unlink", mv.cancel(t, tok) == CancelResult.REMOVED,
          "blockedOn=" + t.blockedOn);
      check("w29aq-cancel-detached", mv.waiters() == 0
          && mv.cancel(t, tok) == CancelResult.LOST, "waiters=" + mv.waiters());
      Fiber t2 = mounted(s, 0);
      enterRunning(t2);
      check("w29aq-cancel-park2", mv.take(t2) == Abi.BLOCK, "state=" + t2.state);
      Object tok2 = t2.waitToken;
      check("w29aq-cancel-unlink-any", mv.cancel(t2), "still waiting");
      check("w29aq-cancel-lost-after-remove",
          mv.cancel(t2, tok2) == CancelResult.LOST && !mv.cancel(t2), "double cancel won");
      Fiber p = mounted(s, 0);
      enterRunning(p);
      p.r[1] = "live";
      boolean reuse = mv.put(p) == Abi.CONTINUE && mv.take(p) == Abi.CONTINUE
          && "live".equals(p.r[0]) && mv.waiters() == 0;
      check("w29aq-cancel-reuse", reuse, "r0=" + p.r[0]);
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }

  /** 4 OS threads hammer one shared cell while single-capability is off. */
  private static void multiThreadContended() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateSingleCapability();
    try {
      check("w29aq-mt-multicap", !RtsSwitchPoints.isSingleCapability(), "still single");
      final MVar mv = new MVar();
      final int threads = 4;
      final int iters = 20_000;
      final AtomicLong puts = new AtomicLong();
      final AtomicLong takes = new AtomicLong();
      Thread[] workers = new Thread[threads];
      for (int i = 0; i < threads; i++) {
        workers[i] = new Thread(() -> {
          Fiber f = new Fiber(50_000, 1 << 16, false);
          for (int k = 0; k < iters; k++) {
            final int v = k;
            if (mv.tryPutDirect(f, Integer.valueOf(v)) == 1L) {
              puts.incrementAndGet();
            }
            if (mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L) {
              takes.incrementAndGet();
            }
          }
        });
      }
      for (Thread w : workers) {
        w.start();
      }
      for (Thread w : workers) {
        try {
          w.join();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          check("w29aq-mt-join", false, "interrupted");
          return;
        }
      }
      Fiber d = new Fiber(50_000, 1 << 16, false);
      long drained = 0;
      while (mv.tryTake(d) == Abi.CONTINUE && d.w[0] == 1L) {
        drained++;
      }
      check("w29aq-mt-conservation", puts.get() == takes.get() + drained,
          "puts=" + puts.get() + " takes=" + takes.get() + " drained=" + drained);
      check("w29aq-mt-drained", mv.isEmpty() && mv.waiters() == 0,
          "full=" + mv.isFull() + " waiters=" + mv.waiters());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** {@code tryTake}/{@code read} parity on empty/full/null cells. */
  private static void tryTakeReadParity() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = mounted(s, 0);
      enterRunning(f);
      MVar mv = new MVar();
      check("w29aq-parity-trytake-empty",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0L, "w0=" + f.w[0]);
      check("w29aq-parity-tryread-empty",
          mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 0L, "w0=" + f.w[0]);
      f.r[1] = "p";
      check("w29aq-parity-seed", mv.put(f) == Abi.CONTINUE && mv.isFull(), "");
      check("w29aq-parity-tryread-full",
          mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 1L && "p".equals(f.r[0]) && mv.isFull(),
          "r0=" + f.r[0]);
      check("w29aq-parity-read",
          mv.read(f) == Abi.CONTINUE && "p".equals(f.r[0]) && mv.isFull(), "r0=" + f.r[0]);
      check("w29aq-parity-trytake-full",
          mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1L && "p".equals(f.r[0]) && mv.isEmpty(),
          "r0=" + f.r[0] + " w0=" + f.w[0]);
      if (FAST_MODE) {
        check("w29aq-parity-syncfast-put", mv.tryPutSyncFast(f, "q"), "");
        check("w29aq-parity-syncfast-read", "q".equals(mv.tryReadSyncFast(f)), "");
        check("w29aq-parity-syncfast-take", "q".equals(mv.tryTakeSyncFast(f)), "");
        check("w29aq-parity-syncfast-miss", mv.tryTakeSyncFast(f) == MVar.FAST_MISS
            && mv.tryReadSyncFast(f) == MVar.FAST_MISS, "");
      }
    } finally {
      unbindQuietly(s);
      s.shutdown();
      RtsSwitchPoints.resetForTests();
    }
  }
}
