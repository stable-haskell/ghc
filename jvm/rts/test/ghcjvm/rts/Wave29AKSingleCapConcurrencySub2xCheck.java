// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.function.Consumer;

/**
 * Wave 29AK: single-capability Tier-3 concurrency gates for the fused
 * {@code MVar} hand-off wake ({@link Scheduler#postHandoffWakeLocked}), the
 * pooled 5-8 {@code TVar} flat-sort scratch, and the {@code ByteArrayOps}
 * element-offset fast path.
 *
 * <ul>
 *   <li>MVar: single-cap ({@code -N1}) and multi-cap ({@code -N4}) ping-pong
 *       value parity, 32-fiber ring hops, contended {@code modifyMVar_},
 *       {@code tryTakeMVar}/{@code tryPutMVar}/{@code readMVar}, and async
 *       {@code throwTo} cancellation of a parked waiter. The single-cap
 *       in-dispatch bypass applies the wake with zero inbox traffic (fused
 *       into the put/take lock section); the fallback path keeps the exact
 *       inbox/drain protocol.</li>
 *   <li>STM: single-cap and multi-cap 1-{@code TVar}, 2-{@code TVar}, and
 *       8-{@code TVar} commit parity, {@code retry} + wake, and {@code orElse}
 *       rollback. The pooled root is reused across commits and the flat
 *       scratch retains no {@code TVar} after finish (INV-HEAP-002).</li>
 *   <li>ByteArray: {@code atomicReadIntArray#}, {@code casIntArray#}, and
 *       {@code fetchAddIntArray#} under 4-thread contention, plus the exact
 *       out-of-bounds behavior on either side of the small-index fast path.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic: passes in default mode and
 * with {@code -Dghcjvm.fastRuntime=true}.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -Xmx1g -cp
 * <rts>:<rts-test> ghcjvm.rts.Wave29AKSingleCapConcurrencySub2xCheck}.
 */
public final class Wave29AKSingleCapConcurrencySub2xCheck {
  private Wave29AKSingleCapConcurrencySub2xCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Fiber parkable(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    f.next = ContinueResume.frame();
    return f;
  }

  private static Fiber mounted(Scheduler s, int cap) {
    Fiber f = parkable(s, cap);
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

  // ------------------------------------------------------------ MVar ping-pong

  /**
   * Strict-alternation ping-pong driven by direct calls. When {@code bypass}
   * holds, the carrier/dispatch record simulates in-dispatch execution so the
   * hand-off wake must apply with zero inbox traffic (the fused single-lock
   * section); otherwise the wake travels the inbox and the driver drains it.
   */
  private static int pingPong(Scheduler s, int rounds, int seed, boolean bypass) {
    Capability cap = s.caps.get(0);
    MVar ma = new MVar();
    MVar mb = new MVar();
    Fiber a = mounted(s, 0);
    Fiber b = mounted(s, 0);
    Fiber seedF = mounted(s, 0);
    Thread self = Thread.currentThread();
    Thread savedCarrier = cap.carrier;
    if (bypass) {
      cap.carrier = self;
    }
    try {
      enterRunning(a);
      if (ma.take(a) != Abi.BLOCK) {
        throw new AssertionError("park a failed: " + a.state);
      }
      enterRunning(b);
      if (mb.take(b) != Abi.BLOCK) {
        throw new AssertionError("park b failed: " + b.state);
      }
      enterRunning(seedF);
      seedF.r[1] = seed;
      if (bypass) {
        cap.dispatchingFiber = seedF;
      }
      try {
        if (ma.put(seedF) != Abi.CONTINUE) {
          throw new AssertionError("seed put failed");
        }
      } finally {
        if (bypass) {
          cap.dispatchingFiber = null;
        }
      }
      // The drain is a no-op when the bypass applied directly (empty inbox,
      // production profile) and applies the fallback wake otherwise, so the
      // driver stays mode-agnostic; the zero-inbox pin below only holds when
      // the bypass gate can fire (untraced production profile).
      drain(s);
      if (a.state != FiberState.READY) {
        throw new AssertionError("seed handoff missed: " + a.state);
      }
      if (FAST_MODE && bypass && (!cap.inbox.isEmpty() || cap.inboxPending)) {
        throw new AssertionError("seed wake used inbox on bypass path");
      }
      int v = seed;
      for (int k = 0; k < rounds; k++) {
        enterRunning(a);
        a.r[1] = v + 1;
        if (bypass) {
          cap.dispatchingFiber = a;
        }
        try {
          if (mb.put(a) != Abi.CONTINUE) {
            throw new AssertionError("a put failed at " + k);
          }
        } finally {
          if (bypass) {
            cap.dispatchingFiber = null;
          }
        }
        drain(s);
        enterRunning(a);
        if (ma.take(a) != Abi.BLOCK) {
          throw new AssertionError("a retake missed at " + k);
        }
        enterRunning(b);
        b.r[1] = v + 2;
        if (bypass) {
          cap.dispatchingFiber = b;
        }
        try {
          if (ma.put(b) != Abi.CONTINUE) {
            throw new AssertionError("b put failed at " + k);
          }
        } finally {
          if (bypass) {
            cap.dispatchingFiber = null;
          }
        }
        drain(s);
        if (k + 1 < rounds) {
          enterRunning(b);
          if (mb.take(b) != Abi.BLOCK) {
            throw new AssertionError("b retake missed at " + k);
          }
        }
        v += 2;
        if (FAST_MODE && bypass && (k & 63) == 0
            && (!cap.inbox.isEmpty() || cap.inboxPending)) {
          throw new AssertionError("bypass wake used inbox at round " + k);
        }
      }
      if (ma.waiters() != 0 || mb.waiters() != 0) {
        throw new AssertionError(
            "waiters leak: " + ma.waiters() + "/" + mb.waiters());
      }
      return v;
    } finally {
      if (bypass) {
        cap.dispatchingFiber = null;
        cap.carrier = savedCarrier;
      }
    }
  }

  private static void mvarPingPongParity() {
    RtsSwitchPoints.resetForTests();
    long base;
    int singleBypass;
    {
      Scheduler s = new Scheduler(1);
      singleBypass = pingPong(s, 200, 1000, true);
      base = MVar.waiterAllocations();
      int v = pingPong(s, 2000, singleBypass, true);
      check("w29ak-pingpong-bypass-value", v == singleBypass + 4000, "v=" + v);
      check("w29ak-pingpong-bypass-zero-waiter-alloc",
          MVar.waiterAllocations() - base <= 2,
          "base=" + base + " now=" + MVar.waiterAllocations());
    }
    int singleFallback;
    {
      Scheduler s = new Scheduler(1);
      singleFallback = pingPong(s, 2000, 7000, false);
    }
    int multi;
    try {
      Scheduler s = new Scheduler(4);
      multi = pingPong(s, 2000, 7000, false);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check("w29ak-pingpong-bypass-seed", singleBypass == 1000 + 400, "v=" + singleBypass);
    check("w29ak-pingpong-single-value", singleFallback == 7000 + 4000, "v=" + singleFallback);
    check("w29ak-pingpong-multi-value", multi == 7000 + 4000, "v=" + multi);
    check("w29ak-pingpong-single-multi-agree", singleFallback == multi,
        singleFallback + "/" + multi);
  }

  // ------------------------------------------------------------------ ring

  private static int ring(Scheduler s, int fibers, int hops, int seed) {
    List<MVar> ring = new ArrayList<>(fibers);
    for (int i = 0; i < fibers; i++) {
      ring.add(new MVar());
    }
    List<Fiber> fs = new ArrayList<>(fibers);
    for (int i = 0; i < fibers; i++) {
      Fiber f = mounted(s, 0);
      fs.add(f);
      enterRunning(f);
      if (ring.get(i).take(f) != Abi.BLOCK) {
        throw new AssertionError("ring park failed at " + i);
      }
    }
    Fiber seedF = mounted(s, 0);
    enterRunning(seedF);
    seedF.r[1] = seed;
    if (ring.get(0).put(seedF) != Abi.CONTINUE) {
      throw new AssertionError("ring seed failed");
    }
    drain(s);
    // Each put hands the token to the next fiber's parked take (the wake
    // delivers the value, completing that take), so a hop is one put: this
    // mirrors the benchmark's take-then-put workers without re-taking an
    // already-delivered token. The putter's own r[0]/r[1] are cleared by
    // consumePut, so the token is tracked in a local.
    int tok = seed;
    int idx = 0;
    for (int h = 0; h < hops; h++) {
      int j = (idx + 1) % fibers;
      Fiber f = fs.get(idx);
      enterRunning(f);
      f.r[1] = tok + 1;
      if (ring.get(j).put(f) != Abi.CONTINUE) {
        throw new AssertionError("ring put failed at hop " + h);
      }
      drain(s);
      if (h + fibers - 1 < hops) {
        enterRunning(f);
        if (ring.get(idx).take(f) != Abi.BLOCK) {
          throw new AssertionError("ring re-park failed at hop " + h);
        }
      }
      tok++;
      idx = j;
    }
    for (int i = 0; i < fibers; i++) {
      if (ring.get(i).waiters() != 0) {
        throw new AssertionError("ring waiters leak at " + i);
      }
    }
    return tok;
  }

  private static void mvarRing() {
    RtsSwitchPoints.resetForTests();
    int single;
    {
      Scheduler s = new Scheduler(1);
      single = ring(s, 32, 3200, 500);
    }
    int multi;
    try {
      Scheduler s = new Scheduler(4);
      multi = ring(s, 32, 3200, 500);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check("w29ak-ring-single", single == 500 + 3200, "v=" + single);
    check("w29ak-ring-multi", multi == 500 + 3200, "v=" + multi);
    check("w29ak-ring-agree", single == multi, single + "/" + multi);
  }

  // -------------------------------------------- modifyMVar_ / try / read

  private static int modifyLoop(Scheduler s, int iters, int seed) {
    MVar m = new MVar();
    Fiber f = mounted(s, 0);
    enterRunning(f);
    f.r[1] = seed;
    if (m.put(f) != Abi.CONTINUE) {
      throw new AssertionError("modify seed failed");
    }
    int v = seed;
    for (int k = 0; k < iters; k++) {
      enterRunning(f);
      if (m.take(f) != Abi.CONTINUE) {
        throw new AssertionError("modify take failed at " + k);
      }
      v = ((Integer) f.r[0]) + 1;
      enterRunning(f);
      f.r[1] = v;
      if (m.put(f) != Abi.CONTINUE) {
        throw new AssertionError("modify put failed at " + k);
      }
    }
    if (m.waiters() != 0) {
      throw new AssertionError("modify waiters leak");
    }
    return v;
  }

  private static void mvarModifyTryRead() {
    RtsSwitchPoints.resetForTests();
    int single;
    {
      Scheduler s = new Scheduler(1);
      single = modifyLoop(s, 5000, 0);
    }
    int multi;
    try {
      Scheduler s = new Scheduler(4);
      multi = modifyLoop(s, 5000, 0);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    check("w29ak-modify-single", single == 5000, "v=" + single);
    check("w29ak-modify-multi", multi == 5000, "v=" + multi);

    RtsSwitchPoints.resetForTests();
    try {
      Scheduler s = new Scheduler(1);
      MVar m = new MVar();
      Fiber f = mounted(s, 0);
      enterRunning(f);
      check("w29ak-trytake-empty-flag", m.tryTake(f) == Abi.CONTINUE && f.w[0] == 0,
          "w=" + f.w[0]);
      enterRunning(f);
      f.r[1] = 41;
      check("w29ak-tryput-flag", m.tryPut(f) == Abi.CONTINUE && f.w[0] == 1,
          "w=" + f.w[0]);
      enterRunning(f);
      check("w29ak-tryread-full",
          m.tryRead(f) == Abi.CONTINUE && f.w[0] == 1
              && Integer.valueOf(41).equals(f.r[0]),
          "w=" + f.w[0] + " r0=" + f.r[0]);
      enterRunning(f);
      check("w29ak-read-full",
          m.read(f) == Abi.CONTINUE && Integer.valueOf(41).equals(f.r[0]),
          "r0=" + f.r[0]);
      enterRunning(f);
      check("w29ak-trytake-full",
          m.tryTake(f) == Abi.CONTINUE && f.w[0] == 1
              && Integer.valueOf(41).equals(f.r[0]),
          "w=" + f.w[0] + " r0=" + f.r[0]);
      enterRunning(f);
      check("w29ak-tryread-empty-flag",
          m.tryRead(f) == Abi.CONTINUE && f.w[0] == 0,
          "w=" + f.w[0]);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void mvarAsyncCancel() {
    for (int ncaps : new int[] {1, 4}) {
      RtsSwitchPoints.resetForTests();
      try {
        Scheduler s = new Scheduler(ncaps);
        MVar m = new MVar();
        Fiber victim = parkable(s, 0);
        check("w29ak-cancel-park-" + ncaps, m.take(victim) == Abi.BLOCK);
        Object token = victim.waitToken;
        check("w29ak-cancel-token-" + ncaps, token != null);
        CancelResult cr = victim.clearBlockForAsync();
        check("w29ak-cancel-removed-" + ncaps, cr == CancelResult.REMOVED, "got=" + cr);
        check("w29ak-cancel-drained-" + ncaps, m.waiters() == 0,
            "waiters=" + m.waiters());
        check("w29ak-cancel-ready-" + ncaps, victim.state == FiberState.READY,
            "state=" + victim.state);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------------------------------------------------------- STM

  private static StmTxn.Outcome commitN(Scheduler s, Fiber f, TVar[] cells, int[] vals) {
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (int i = 0; i < cells.length; i++) {
      txn.write(cells[i], vals[i]);
    }
    for (TVar cell : cells) {
      txn.read(cell);
    }
    return txn.finish(f, false);
  }

  private static void stmCommits() {
    for (int ncaps : new int[] {1, 4}) {
      RtsSwitchPoints.resetForTests();
      Scheduler s = new Scheduler(ncaps);
      try {
        // 1-TVar.
        TVar one = Stm.newTVar(0);
        Fiber f = mounted(s, 0);
        f.currentTxn = null;
        StmTxn t1 = StmTxn.acquire(f, StmTxn.NO_TRACE);
        t1.write(one, 7);
        check("w29ak-stm-1tvar-commit-" + ncaps,
            t1.finish(f, false) == StmTxn.Outcome.COMMITTED);
        check("w29ak-stm-1tvar-value-" + ncaps,
            Integer.valueOf(7).equals(Stm.readTVarIO(one)),
            "got=" + Stm.readTVarIO(one));
        // 2-TVar transfer loop (bank shape), pooled root reuse.
        TVar from = Stm.newTVar(2000);
        TVar to = Stm.newTVar(2000);
        StmTxn first = null;
        boolean reused = true;
        for (int k = 0; k < 200; k++) {
          StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
          if (k == 0) {
            first = txn;
          } else if (txn != first) {
            reused = false;
          }
          int a = (Integer) txn.read(from);
          txn.write(from, a - 1);
          int b = (Integer) txn.read(to);
          txn.write(to, b + 1);
          if (txn.finish(f, false) != StmTxn.Outcome.COMMITTED) {
            check("w29ak-stm-2tvar-commit-" + ncaps, false, "round=" + k);
            return;
          }
        }
        check("w29ak-stm-2tvar-committed-" + ncaps, true);
        check("w29ak-stm-2tvar-reuse-" + ncaps, reused && f.stmTxnCache == first);
        check("w29ak-stm-2tvar-conserved-" + ncaps,
            ((Integer) Stm.readTVarIO(from)) + ((Integer) Stm.readTVarIO(to)) == 4000,
            "from=" + Stm.readTVarIO(from) + " to=" + Stm.readTVarIO(to));
        // 8-TVar (flat scratch path), twice for reuse.
        TVar[] cells = new TVar[8];
        int[] vals = new int[8];
        for (int i = 0; i < 8; i++) {
          cells[i] = Stm.newTVar(i);
          vals[i] = 100 + i;
        }
        check("w29ak-stm-8tvar-commit1-" + ncaps,
            commitN(s, f, cells, vals) == StmTxn.Outcome.COMMITTED);
        for (int i = 0; i < 8; i++) {
          vals[i] = 200 + i;
        }
        check("w29ak-stm-8tvar-commit2-" + ncaps,
            commitN(s, f, cells, vals) == StmTxn.Outcome.COMMITTED);
        boolean allMatch = true;
        for (int i = 0; i < 8; i++) {
          if (!Integer.valueOf(200 + i).equals(Stm.readTVarIO(cells[i]))) {
            allMatch = false;
          }
        }
        check("w29ak-stm-8tvar-values-" + ncaps, allMatch);
        StmTxn cached = f.stmTxnCache;
        check("w29ak-stm-scratch-clean-" + ncaps,
            cached == null || !cached.flatScratchRetainedForTest());
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  private static void stmRetryWake() {
    for (int ncaps : new int[] {1, 4}) {
      RtsSwitchPoints.resetForTests();
      Scheduler s = new Scheduler(ncaps);
      try {
        TVar a = Stm.newTVar(0);
        Fiber waiter = mounted(s, 0);
        StmTxn txn = StmTxn.acquire(waiter, StmTxn.NO_TRACE);
        txn.read(a);
        check("w29ak-stm-retry-park-" + ncaps,
            txn.finish(waiter, true) == StmTxn.Outcome.RETRY,
            "state=" + waiter.state);
        check("w29ak-stm-retry-blocked-" + ncaps,
            waiter.state == FiberState.BLOCKED, "state=" + waiter.state);
        Fiber writer = mounted(s, 0);
        StmTxn wtxn = StmTxn.acquire(writer, StmTxn.NO_TRACE);
        wtxn.write(a, 7);
        check("w29ak-stm-retry-commit-" + ncaps,
            wtxn.finish(writer, false) == StmTxn.Outcome.COMMITTED);
        drain(s);
        check("w29ak-stm-retry-woken-" + ncaps,
            waiter.state == FiberState.READY && waiter.blockedOn == null
                && waiter.waitToken == null,
            "state=" + waiter.state);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  private static void stmOrElse() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    try {
      TVar a = Stm.newTVar(0);
      TVar b = Stm.newTVar(0);
      Fiber f = mounted(s, 0);
      Consumer<StmTxn> left =
          t -> {
            Object e = t.read(a);
            t.write(a, 99);
            if (((Integer) e).intValue() == 0) {
              Stm.retry();
            }
          };
      Consumer<StmTxn> right = t -> t.write(b, 42);
      StmTxn.Outcome out = Stm.orElse(f, StmTxn.NO_TRACE, left, right);
      check("w29ak-stm-orelse-commit", out == StmTxn.Outcome.COMMITTED, "out=" + out);
      check("w29ak-stm-orelse-rollback",
          Integer.valueOf(0).equals(Stm.readTVarIO(a))
              && Integer.valueOf(42).equals(Stm.readTVarIO(b)),
          "a=" + Stm.readTVarIO(a) + " b=" + Stm.readTVarIO(b));
      // Both branches retry: parks.
      Fiber g = mounted(s, 0);
      Consumer<StmTxn> rl =
          t -> {
            if (((Integer) t.read(a)).intValue() == 0) {
              Stm.retry();
            }
          };
      Consumer<StmTxn> rr =
          t -> {
            if (((Integer) t.read(b)).intValue() == 42) {
              Stm.retry();
            }
          };
      StmTxn.Outcome out2 = Stm.orElse(g, StmTxn.NO_TRACE, rl, rr);
      check("w29ak-stm-orelse-both-retry", out2 == StmTxn.Outcome.RETRY, "out=" + out2);
      Stm.cancel(g);
      check("w29ak-stm-orelse-cancel-ready", g.state == FiberState.READY,
          "state=" + g.state);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // -------------------------------------------------------------- ByteArray

  private static void byteArraySingle() {
    Object ba = ByteArrayOps.newByteArray(8);
    ByteArrayOps.atomicWriteWord(ba, 0, 10L);
    check("w29ak-ba-read", ByteArrayOps.atomicReadWord(ba, 0) == 10L);
    check("w29ak-ba-cas-win", ByteArrayOps.casWord(ba, 0, 10L, 11L) == 10L);
    check("w29ak-ba-cas-read", ByteArrayOps.atomicReadWord(ba, 0) == 11L);
    check("w29ak-ba-cas-lose", ByteArrayOps.casWord(ba, 0, 10L, 12L) == 11L);
    check("w29ak-ba-cas-kept", ByteArrayOps.atomicReadWord(ba, 0) == 11L);
    check("w29ak-ba-fetchadd", ByteArrayOps.fetchAddWord(ba, 0, 5L) == 11L);
    check("w29ak-ba-fetchadd-read", ByteArrayOps.atomicReadWord(ba, 0) == 16L);
    boolean neg = false;
    try {
      ByteArrayOps.atomicReadWord(ba, -1L);
    } catch (IndexOutOfBoundsException expected) {
      neg = true;
    }
    check("w29ak-ba-elem-negative", neg);
    boolean huge = false;
    try {
      ByteArrayOps.atomicReadWord(ba, 1L << 30);
    } catch (IndexOutOfBoundsException | ArithmeticException expected) {
      huge = true;
    }
    check("w29ak-ba-elem-huge", huge);
  }

  private static void byteArrayContended() throws Exception {
    final Object ba = ByteArrayOps.newByteArray(8);
    ByteArrayOps.atomicWriteWord(ba, 0, 0L);
    int threads = 4;
    int adds = 2500;
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(threads);
    for (int t = 0; t < threads; t++) {
      Thread th = new Thread(
          () -> {
            try {
              start.await();
              for (int i = 0; i < adds; i++) {
                ByteArrayOps.fetchAddWord(ba, 0, 1L);
              }
              int won = 0;
              int attempts = 0;
              while (won < adds) {
                long cur = ByteArrayOps.atomicReadWord(ba, 0);
                if (ByteArrayOps.casWord(ba, 0, cur, cur + 1) == cur) {
                  won++;
                }
                if (++attempts > adds * 1000) {
                  break;
                }
              }
            } catch (InterruptedException e) {
              Thread.currentThread().interrupt();
            } finally {
              done.countDown();
            }
          });
      th.setDaemon(true);
      th.start();
    }
    start.countDown();
    boolean finished = done.await(60, TimeUnit.SECONDS);
    check("w29ak-ba-4thread-done", finished);
    long expect = 2L * threads * adds;
    check("w29ak-ba-4thread-sum", ByteArrayOps.atomicReadWord(ba, 0) == expect,
        "got=" + ByteArrayOps.atomicReadWord(ba, 0) + " want=" + expect);
  }

  // -------------------------------------------------------- bytecode report

  private static int codeSize(Class<?> c, String method) {
    String res = c.getSimpleName() + ".class";
    try (var raw = c.getResourceAsStream(res)) {
      if (raw == null) {
        return -1;
      }
      byte[] bytes = raw.readAllBytes();
      ClassModel cm = ClassFile.of().parse(bytes);
      for (MethodModel mm : cm.methods()) {
        if (!mm.methodName().stringValue().equals(method)) {
          continue;
        }
        var code = mm.code();
        if (code.isEmpty()) {
          return -1;
        }
        int sum = 0;
        for (CodeElement e : code.get()) {
          if (e instanceof Instruction i) {
            sum += i.sizeInBytes();
          }
        }
        return sum;
      }
      return -1;
    } catch (Exception e) {
      return -1;
    }
  }

  private static void reportBytecode(String label, Class<?> c, String method) {
    int size = codeSize(c, method);
    System.out.println("w29ak-bytecode " + label + "=" + size);
    check("w29ak-bytecode-" + label + "-present", size >= 0, "missing " + label);
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    mvarPingPongParity();
    mvarRing();
    mvarModifyTryRead();
    mvarAsyncCancel();
    stmCommits();
    stmRetryWake();
    stmOrElse();
    byteArraySingle();
    try {
      byteArrayContended();
    } catch (Exception e) {
      check("w29ak-ba-4thread-run", false, String.valueOf(e));
    }
    reportBytecode("MVar.put", MVar.class, "put");
    reportBytecode("MVar.take", MVar.class, "take");
    reportBytecode("MVar.postWake", MVar.class, "postWake");
    reportBytecode("Scheduler.postHandoffWakeLocked", Scheduler.class, "postHandoffWakeLocked");
    reportBytecode("StmTxn.read", StmTxn.class, "read");
    reportBytecode("StmTxn.write", StmTxn.class, "write");
    reportBytecode("StmTxn.finish", StmTxn.class, "finish");
    reportBytecode("ByteArrayOps.atomicReadWord", ByteArrayOps.class, "atomicReadWord");
    reportBytecode("ByteArrayOps.casWord", ByteArrayOps.class, "casWord");
    reportBytecode("ByteArrayOps.fetchAddWord", ByteArrayOps.class, "fetchAddWord");
    reportBytecode("ByteArrayOps.elem", ByteArrayOps.class, "elem");
    System.out.println("wave29ak-singlecap-concurrency-sub2x " + checks + " checks failures "
        + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
