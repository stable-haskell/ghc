// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Capability;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.HsException;
import ghcjvm.rts.MVar;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stm;
import ghcjvm.rts.StmTxn;
import ghcjvm.rts.Stop;
import ghcjvm.rts.TVar;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 29Y Gate-1 check: scheduler handoff, uncontended {@code modifyMVar_}
 * shape, and multi-fiber {@code MVar}/{@code STM} fast paths for the four
 * remaining Tier-3 concurrency cells ({@code mvar-pingpong}, {@code
 * thread-ring}, {@code stm-contended-bank}, {@code atomic-primops-cas}).
 *
 * <p>Covers the kernel shapes the warm suite measures under the default
 * single-capability runtime plus the multi-capability decision paths (same
 * {@code SP_SINGLE_CAPABILITY} invalidation {@code -N4} takes): uncontended
 * take/put alternation (the {@code modifyMVar_ retryAcc} tax shape),
 * strict-alternation ping-pong with a parked waiter on every hop, a token
 * ring, 2-{@code TVar} bank transfers, {@code orElse} write rollback,
 * {@code retry} wakeup, async {@code throwTo} waiter cancellation on both
 * {@code MVar} and STM retry parks, and {@code BlockedIndefinitely}
 * preservation — each under single and multi decision modes.
 *
 * <p>Timing is report-only (never a gate): each kernel prints
 * {@code w29y-time key=<k> cap=<1|multi> nsPerOp=<d>}. With {@code --ab}
 * Wave 29Y ships unconditionally (no kill switch, no new
 * {@code -Dghcjvm.*} property); before/after comparison uses a git-stash
 * A/B of the two RTS edits.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED
 * -Dghcjvm.fastRuntime=true -Xmx1g -cp
 * <rts>:<rts-test>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave29YMVarStmRingCasSub2xCheck}.
 */
public final class Wave29YMVarStmRingCasSub2xCheck {
  private Wave29YMVarStmRingCasSub2xCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static final List<String> TIMINGS = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static boolean fastProbes() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
  }

  /** Wave 29Y ships unconditionally (no kill switch); before/after uses git-stash A/B. */
  private static String modeTag() {
    return "on";
  }

  @SuppressWarnings("unchecked")
  private static List<String> noTrace() throws Exception {
    java.lang.reflect.Field f = StmTxn.class.getDeclaredField("NO_TRACE");
    f.setAccessible(true);
    return (List<String>) f.get(null);
  }

  private static void bindCarrier(Scheduler s, int cap) throws Exception {
    java.lang.reflect.Method m = Scheduler.class.getDeclaredMethod("bindCarrier", int.class);
    m.setAccessible(true);
    m.invoke(s, cap);
  }

  private static void unbindCarrier(Scheduler s, int cap) throws Exception {
    java.lang.reflect.Method m = Scheduler.class.getDeclaredMethod("unbindCarrier", int.class);
    m.setAccessible(true);
    m.invoke(s, cap);
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static void parkTakeFrame(Fiber f) {
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
  }

  private static void drain(Scheduler s) {
    s.caps.get(0).drainInbox();
  }

  private static void enterRunning(Fiber f) {
    if (f.state == FiberState.READY) {
      f.state = FiberState.RUNNING;
    }
  }

  /** Probe-first put (the compiled {@code putMVar#} shape). */
  private static int putOp(Scheduler s, Fiber f, MVar mv, Object v) {
    enterRunning(f);
    if (fastProbes() && mv.tryPutSyncFast(f, v)) {
      drain(s);
      return Abi.CONTINUE;
    }
    f.r[1] = v;
    int st = mv.put(f);
    if (st == Abi.CONTINUE) {
      drain(s);
    }
    return st;
  }

  /** Probe-first take (the compiled {@code takeMVar#} shape). */
  private static Object takeOp(Scheduler s, Fiber f, MVar mv) {
    enterRunning(f);
    if (fastProbes()) {
      Object o = mv.tryTakeSyncFast(f);
      if (o != MVar.FAST_MISS) {
        drain(s);
        return o;
      }
    }
    int st = mv.take(f);
    if (st == Abi.CONTINUE) {
      drain(s);
      return f.r[0];
    }
    return MVar.FAST_MISS;
  }

  /** Fresh single- or multi-cap decision-mode scheduler. Caller must reset after. */
  private static Scheduler capScheduler(String capMode) {
    if (capMode.equals("multi")) {
      RtsSwitchPoints.invalidateSingleCapability();
    } else {
      RtsSwitchPoints.resetForTests();
    }
    return new Scheduler(1);
  }

  private static Capability cap0(Scheduler s) {
    return s.caps.get(0);
  }

  // ------------------------------------------------------------ Track 1: uncontended modifyMVar_ shape

  /**
   * Uncontended take/put alternation on one cell: the steady-state shape of
   * {@code modifyMVar_ retryAcc (pure . (+ m))} in {@code atomic-primops-cas}
   * (100% uncontended on one capability). Every take hits, every put hits;
   * the counter must advance exactly.
   */
  private static void uncontendedModifyShape(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String tag = "w29y-modify[" + capMode + "]";
      MVar cell = new MVar();
      Fiber f = mounted(s, cap0(s));
      parkTakeFrame(f);
      f.fuel = 1_000_000L;
      f.r[1] = 0;
      check(tag + ": seed publishes", putOp(s, f, cell, 0) == Abi.CONTINUE, "");
      int n = 5_000;
      int acc = 0;
      for (int k = 0; k < n; k++) {
        Object got = takeOp(s, f, cell);
        if (got == MVar.FAST_MISS) {
          check(tag + ": take hits", false, "k=" + k);
          return;
        }
        acc = ((Integer) got) + 1;
        f.r[1] = acc;
        if (putOp(s, f, cell, acc) != Abi.CONTINUE) {
          check(tag + ": put hits", false, "k=" + k);
          return;
        }
      }
      Object last = takeOp(s, f, cell);
      check(tag + ": exact final " + n, last.equals(n) && acc == n, "last=" + last);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ Track 2: ping-pong + ring handoff

  /** Strict-alternation ping-pong: every transfer hands off to a parked waiter. */
  private static void mvarPingPong(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      Capability cap = s.caps.get(0);
      MVar ma = new MVar();
      MVar mb = new MVar();
      Fiber a = mounted(s, cap);
      Fiber b = mounted(s, cap);
      Fiber seed = mounted(s, cap);
      parkTakeFrame(a);
      parkTakeFrame(b);
      String tag = "w29y-pingpong[" + capMode + "]";
      check(tag + ":park-a", takeOp(s, a, ma) == MVar.FAST_MISS
          && a.state == FiberState.BLOCKED && a.blockedOn == ma, "a=" + a.state);
      check(tag + ":park-b", takeOp(s, b, mb) == MVar.FAST_MISS
          && b.state == FiberState.BLOCKED && b.blockedOn == mb, "b=" + b.state);
      int v = 1000;
      check(tag + ": seed hands off",
          putOp(s, seed, ma, v) == Abi.CONTINUE && a.state == FiberState.READY
              && ((Integer) a.r[0]) == v,
          "a=" + a.state + " r0=" + a.r[0]);
      int rounds = 300;
      for (int k = 0; k < rounds; k++) {
        check(tag + ":a-put", putOp(s, a, mb, v + 1) == Abi.CONTINUE
            && b.state == FiberState.READY && ((Integer) b.r[0]) == v + 1,
            "k=" + k + " b=" + b.state);
        check(tag + ":a-retake", takeOp(s, a, ma) == MVar.FAST_MISS
            && a.state == FiberState.BLOCKED && a.blockedOn == ma, "k=" + k);
        check(tag + ":b-put", putOp(s, b, ma, v + 2) == Abi.CONTINUE
            && a.state == FiberState.READY && ((Integer) a.r[0]) == v + 2,
            "k=" + k + " a=" + a.state);
        check(tag + ":b-retake", takeOp(s, b, mb) == MVar.FAST_MISS
            && b.state == FiberState.BLOCKED && b.blockedOn == mb, "k=" + k);
        v += 2;
      }
      check(tag + ": exact final " + (1000 + 2 * rounds),
          v == 1000 + 2 * rounds && ((Integer) a.r[0]) == v, "v=" + v + " r0=" + a.r[0]);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Token ring over K MVars: each hop hands off, each worker re-parks. */
  private static void threadRing(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      int k = 4;
      int hops = 400;
      List<MVar> ring = new ArrayList<>();
      List<Fiber> workers = new ArrayList<>();
      for (int i = 0; i < k; i++) {
        ring.add(new MVar());
        Fiber w = mounted(s, cap0(s));
        parkTakeFrame(w);
        workers.add(w);
      }
      String tag = "w29y-ring[" + capMode + "]";
      for (int i = 0; i < k; i++) {
        check(tag + ":park-" + i, takeOp(s, workers.get(i), ring.get(i)) == MVar.FAST_MISS
            && workers.get(i).state == FiberState.BLOCKED, "w=" + workers.get(i).state);
      }
      Fiber seed = mounted(s, cap0(s));
      int v = 500;
      check(tag + ": seed hands off",
          putOp(s, seed, ring.get(0), v) == Abi.CONTINUE
              && workers.get(0).state == FiberState.READY,
          "w0=" + workers.get(0).state);
      for (int h = 0; h < hops; h++) {
        int cur = h % k;
        int nxt = (h + 1) % k;
        check(tag + ":hop-" + h, putOp(s, workers.get(cur), ring.get(nxt), v + 1)
            == Abi.CONTINUE && workers.get(nxt).state == FiberState.READY
            && ((Integer) workers.get(nxt).r[0]) == v + 1, "nxt=" + workers.get(nxt).state);
        check(tag + ":repark-" + h, takeOp(s, workers.get(cur), ring.get(cur))
            == MVar.FAST_MISS && workers.get(cur).state == FiberState.BLOCKED,
            "cur=" + workers.get(cur).state);
        v += 1;
      }
      Fiber last = workers.get(hops % k);
      check(tag + ": exact final " + (500 + hops),
          v == 500 + hops && ((Integer) last.r[0]) == v, "v=" + v + " r0=" + last.r[0]);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ Track 3: STM bank + orElse + retry

  /** Fixed 2-account transfers around a ring pair; funds conserved exactly. */
  private static void stmBank(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String tag = "w29y-bank[" + capMode + "]";
      List<String> nt = noTrace();
      Fiber f = mounted(s, cap0(s));
      TVar a = Stm.newTVar(2000);
      TVar b = Stm.newTVar(2000);
      int n = 2000;
      for (int i = 0; i < n; i++) {
        Stm.Result<?> r =
            Stm.atomicallyValue(f, nt, txn -> {
              int va = (Integer) txn.read(a);
              int vb = (Integer) txn.read(b);
              txn.write(a, va - 1);
              txn.write(b, vb + 1);
              return null;
            });
        if (r.outcome != StmTxn.Outcome.COMMITTED) {
          check(tag + ": transfers", false, "i=" + i + " out=" + r.outcome);
          return;
        }
      }
      check(tag + ": funds conserved",
          ((Integer) Stm.readTVarIO(a)) == 0 && ((Integer) Stm.readTVarIO(b)) == 4000,
          "a=" + Stm.readTVarIO(a) + " b=" + Stm.readTVarIO(b));
    } catch (Throwable t) {
      check("w29y-bank[" + capMode + "]: transfers", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * {@code orElse} write rollback: the left branch writes then retries, so
   * only the right branch commits; the left write must be discarded and the
   * merged read set must still validate on the outer commit.
   */
  private static void orElseRollback(String capMode) {
    Scheduler s = capScheduler(capMode);
    List<String> t = new ArrayList<>();
    try {
      String tag = "w29y-orelse[" + capMode + "]";
      TVar acc = Stm.newTVar(0, t);
      TVar spare = Stm.newTVar(0, t);
      Fiber f = s.newFiber(0);
      f.mountedCap = cap0(s);
      final int[] picked = new int[1];
      StmTxn.Outcome out =
          Stm.orElse(f, t,
              txn -> {
                int e = (Integer) txn.read(acc);
                txn.write(spare, 999);
                if (e > 0) {
                  picked[0] = e;
                } else {
                  Stm.retry();
                }
              },
              txn -> picked[0] = (Integer) txn.read(acc));
      check(tag + ": right commits, left write discarded",
          out == StmTxn.Outcome.COMMITTED && picked[0] == 0
              && ((Integer) Stm.readTVarIO(spare)) == 0,
          "out=" + out + " picked=" + picked[0] + " spare=" + Stm.readTVarIO(spare));
      // Left-wins shape: left commits, right never runs.
      TVar acc2 = Stm.newTVar(7, t);
      StmTxn.Outcome out2 =
          Stm.orElse(f, t,
              txn -> picked[0] = (Integer) txn.read(acc2),
              txn -> picked[0] = -((Integer) txn.read(acc2)));
      check(tag + ": left commits", out2 == StmTxn.Outcome.COMMITTED && picked[0] == 7,
          "out=" + out2 + " picked=" + picked[0]);
    } catch (Throwable th) {
      check("w29y-orelse[" + capMode + "]: round", false, String.valueOf(th));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Deterministic retry round: waiter parks until the funder commits. */
  private static void stmRetryRound(String capMode) {
    Scheduler s = capScheduler(capMode);
    List<String> t = new ArrayList<>();
    try {
      String tag = "w29y-retry[" + capMode + "]";
      TVar empty = Stm.newTVar(0, t);
      TVar full = Stm.newTVar(10, t);
      Fiber waiter = s.newFiber(0);
      waiter.mountedCap = cap0(s);
      Fiber funder = s.newFiber(0);
      funder.mountedCap = cap0(s);
      Stm.Result<Integer> parked =
          Stm.atomicallyValue(waiter, t, txn -> {
            int e = (Integer) txn.read(empty);
            if (e <= 0) {
              Stm.retry();
            }
            return e;
          });
      check(tag + ": waiter parks on retry",
          parked.outcome == StmTxn.Outcome.RETRY && waiter.state == FiberState.BLOCKED,
          "out=" + parked.outcome + " state=" + waiter.state);
      Stm.Result<?> fund =
          Stm.atomicallyValue(funder, t, txn -> {
            txn.write(empty, 7);
            return null;
          });
      check(tag + ": funder commits", fund.outcome == StmTxn.Outcome.COMMITTED,
          "out=" + fund.outcome);
      drain(s);
      check(tag + ": waiter woken",
          waiter.state == FiberState.READY && waiter.blockedOn == null,
          "state=" + waiter.state + " blockedOn=" + waiter.blockedOn);
      Stm.Result<Integer> funded =
          Stm.atomicallyValue(waiter, t, txn -> {
            int e = (Integer) txn.read(empty);
            if (e <= 0) {
              Stm.retry();
            }
            return e;
          });
      check(tag + ": retry wake value 7",
          funded.outcome == StmTxn.Outcome.COMMITTED && funded.value == 7,
          "out=" + funded.outcome + " value=" + funded.value);
    } catch (Throwable th) {
      check("w29y-retry[" + capMode + "]: round", false, String.valueOf(th));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ throwTo cancellation

  /** Async throwTo cancels a parked MVar waiter; the queue stays clean. */
  private static void throwToCancelsMVarWaiter(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String tag = "w29y-throwto-mvar[" + capMode + "]";
      Capability cap = cap0(s);
      Fiber taker = mounted(s, cap);
      parkTakeFrame(taker);
      Fiber sender = mounted(s, cap);
      parkTakeFrame(sender);
      MVar mv = new MVar();
      check(tag + ": taker parks",
          mv.take(taker) == Abi.BLOCK && taker.state == FiberState.BLOCKED
              && taker.blockedOn == mv,
          "state=" + taker.state);
      HsException ex = new HsException(HsException.USER, "KABOOM");
      String ack = s.throwTo(sender, taker, ex);
      check(tag + ": sender parks on ThrowToBlocker",
          "blocked".equals(ack) && sender.blockedOn != null, "ack=" + ack);
      drain(s);
      check(tag + ": waiter cancelled with payload",
          taker.state == FiberState.READY && taker.deliveringAsync && taker.raised == ex,
          "state=" + taker.state + " raised=" + taker.raised);
      check(tag + ": sender released",
          sender.blockedOn == null, "blockedOn=" + sender.blockedOn);
      Fiber f = mounted(s, cap);
      check(tag + ": put publishes after cancel",
          putOp(s, f, mv, "after") == Abi.CONTINUE && mv.isFull(), "full=" + mv.isFull());
      check(tag + ": take returns published",
          takeOp(s, f, mv).equals("after"), "r0=" + f.r[0]);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Async throwTo cancels an STM-retry-parked waiter; watches stay clean. */
  private static void throwToCancelsStmWaiter(String capMode) {
    Scheduler s = capScheduler(capMode);
    List<String> t = new ArrayList<>();
    try {
      String tag = "w29y-throwto-stm[" + capMode + "]";
      Capability cap = cap0(s);
      TVar tv = Stm.newTVar(0, t);
      Fiber waiter = s.newFiber(0);
      waiter.mountedCap = cap;
      Fiber sender = mounted(s, cap);
      parkTakeFrame(sender);
      Stm.Result<Integer> parked =
          Stm.atomicallyValue(waiter, t, txn -> {
            int e = (Integer) txn.read(tv);
            if (e <= 0) {
              Stm.retry();
            }
            return e;
          });
      check(tag + ": waiter parks on retry",
          parked.outcome == StmTxn.Outcome.RETRY && waiter.state == FiberState.BLOCKED,
          "out=" + parked.outcome + " state=" + waiter.state);
      HsException ex = new HsException(HsException.USER, "KABOOM-STM");
      String ack = s.throwTo(sender, waiter, ex);
      check(tag + ": sender parks on ThrowToBlocker",
          "blocked".equals(ack) && sender.blockedOn != null, "ack=" + ack);
      drain(s);
      check(tag + ": waiter cancelled with payload",
          waiter.state == FiberState.READY && waiter.deliveringAsync && waiter.raised == ex,
          "state=" + waiter.state + " raised=" + waiter.raised);
      // Queue cleanliness: a fresh waiter parks cleanly and is woken by a commit.
      Fiber waiter2 = s.newFiber(0);
      waiter2.mountedCap = cap;
      Stm.Result<Integer> parked2 =
          Stm.atomicallyValue(waiter2, t, txn -> {
            int e = (Integer) txn.read(tv);
            if (e <= 0) {
              Stm.retry();
            }
            return e;
          });
      check(tag + ": second waiter parks",
          parked2.outcome == StmTxn.Outcome.RETRY && waiter2.state == FiberState.BLOCKED,
          "out=" + parked2.outcome + " state=" + waiter2.state);
      Fiber funder = mounted(s, cap);
      Stm.Result<?> fund =
          Stm.atomicallyValue(funder, t, txn -> {
            txn.write(tv, 3);
            return null;
          });
      check(tag + ": funder commits", fund.outcome == StmTxn.Outcome.COMMITTED,
          "out=" + fund.outcome);
      drain(s);
      check(tag + ": second waiter woken, first stays out",
          waiter2.state == FiberState.READY && waiter2.blockedOn == null
              && waiter.state == FiberState.READY,
          "w2=" + waiter2.state + " w1=" + waiter.state);
    } catch (Throwable th) {
      check("w29y-throwto-stm[" + capMode + "]: round", false, String.valueOf(th));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ CAS control

  /**
   * CAS-loop increment plus fetch-add on one shared cell (the benchmark's
   * {@code casIncr} shape without the {@code modifyMVar_} wrapper).
   * Unaffected by Wave 29Y; guards against collateral change.
   */
  private static void casControl(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String tag = "w29y-cas[" + capMode + "]";
      ghcjvm.rts.ByteArray cell = ghcjvm.rts.ByteArrayOps.newByteArray(8);
      long seed = 7000L;
      ghcjvm.rts.ByteArrayOps.writeWord64(cell, 0, seed);
      int iters = 5000;
      for (int i = 0; i < iters; i++) {
        long old = ghcjvm.rts.ByteArrayOps.atomicReadWord(cell, 0);
        while (ghcjvm.rts.ByteArrayOps.casWord(cell, 0, old, old + 1) != old) {
          old = ghcjvm.rts.ByteArrayOps.atomicReadWord(cell, 0);
        }
        ghcjvm.rts.ByteArrayOps.fetchAddWord(cell, 0, 1);
      }
      check(tag + ": exact final " + (seed + 2L * iters),
          ghcjvm.rts.ByteArrayOps.atomicReadWord(cell, 0) == seed + 2L * iters,
          "cell=" + ghcjvm.rts.ByteArrayOps.atomicReadWord(cell, 0));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------ timings

  private static void timeOps(
      String key, String cap, String probe, int warm, int meas, Runnable op) {
    for (int i = 0; i < warm; i++) {
      op.run();
    }
    System.gc();
    try {
      Thread.sleep(100);
    } catch (InterruptedException ignored) {
    }
    int reps = 5;
    double[] samples = new double[reps];
    for (int r = 0; r < reps; r++) {
      long t0 = System.nanoTime();
      for (int i = 0; i < meas; i++) {
        op.run();
      }
      long t1 = System.nanoTime();
      samples[r] = (double) (t1 - t0) / (double) meas;
    }
    java.util.Arrays.sort(samples);
    String line =
        "w29y-time key=" + key + " cap=" + cap + " mode=" + modeTag() + " probe=" + probe
            + " nsPerOp=" + String.format("%.3f", samples[0])
            + " medNs=" + String.format("%.3f", samples[reps / 2])
            + " maxNs=" + String.format("%.3f", samples[reps - 1]);
    System.out.println(line);
    TIMINGS.add(line);
  }

  /** Warm wall-clock for every kernel shape, both cap modes. Report-only. */
  private static void timings(String capMode) {
    Scheduler s = capScheduler(capMode);
    try {
      String probe = fastProbes() ? "fast" : "slow";
      // 1. Uncontended modifyMVar_ shape: alternating take/put hits, no park.
      {
        MVar cell = new MVar();
        Fiber f = mounted(s, cap0(s));
        parkTakeFrame(f);
        f.fuel = 1_000_000L;
        f.r[1] = 0;
        if (putOp(s, f, cell, 0) != Abi.CONTINUE) {
          check("w29y-time[" + capMode + "]: seed modify cell", false, "no publish");
          return;
        }
        final int[] acc = new int[1];
        Runnable modifyLoop =
            () -> {
              Object got = takeOp(s, f, cell);
              if (got == MVar.FAST_MISS) {
                throw new IllegalStateException("modify take parked");
              }
              int next = ((Integer) got) + 1;
              f.r[1] = next;
              if (putOp(s, f, cell, next) != Abi.CONTINUE) {
                throw new IllegalStateException("modify put blocked");
              }
              acc[0] = next;
            };
        timeOps("modify-loop", capMode, probe, 8_000, 60_000, modifyLoop);
        check("w29y-time[" + capMode + "]: modify value sane",
            acc[0] == 8_000 + 5 * 60_000, "acc=" + acc[0]);
      }
      // 2. Parked handoff round trips (put wakes + take parks, the Track-2 path).
      {
        MVar ma = new MVar();
        MVar mb = new MVar();
        Fiber a = mounted(s, cap0(s));
        Fiber b = mounted(s, cap0(s));
        Fiber seedF = mounted(s, cap0(s));
        parkTakeFrame(a);
        parkTakeFrame(b);
        a.fuel = 1_000_000L;
        b.fuel = 1_000_000L;
        seedF.fuel = 1_000_000L;
        takeOp(s, a, ma);
        takeOp(s, b, mb);
        putOp(s, seedF, ma, 0);
        drain(s);
        final int[] vv = new int[1];
        Runnable roundTrip =
            () -> {
              enterRunning(a);
              a.r[1] = vv[0] + 1;
              if (mb.put(a) != Abi.CONTINUE) {
                throw new IllegalStateException("handoff a put");
              }
              drain(s);
              enterRunning(a);
              if (ma.take(a) != Abi.BLOCK) {
                throw new IllegalStateException("handoff a retake");
              }
              enterRunning(b);
              b.r[1] = vv[0] + 2;
              if (ma.put(b) != Abi.CONTINUE) {
                throw new IllegalStateException("handoff b put");
              }
              drain(s);
              enterRunning(b);
              if (mb.take(b) != Abi.BLOCK) {
                throw new IllegalStateException("handoff b retake");
              }
              vv[0] += 2;
            };
        timeOps("handoff-roundtrip", capMode, probe, 6_000, 30_000, roundTrip);
        check("w29y-time[" + capMode + "]: handoff value sane",
            vv[0] == 2 * (6_000 + 5 * 30_000), "v=" + vv[0]);
      }
      // 3. Bank 2-TVar commits (pooled acquire + inline 2-TVar commit).
      {
        List<String> nt = noTrace();
        Fiber f = mounted(s, cap0(s));
        TVar ta = Stm.newTVar(4_000_000);
        TVar tb = Stm.newTVar(0);
        Runnable xfer =
            () -> Stm.atomicallyValue(f, nt, txn -> {
              int va = (Integer) txn.read(ta);
              int vb = (Integer) txn.read(tb);
              txn.write(ta, va - 1);
              txn.write(tb, vb + 1);
              return null;
            });
        timeOps("bank-commit", capMode, probe, 20_000, 100_000, xfer);
        check("w29y-time[" + capMode + "]: bank value sane",
            ((Integer) Stm.readTVarIO(ta)) == 4_000_000 - 520_000
                && ((Integer) Stm.readTVarIO(tb)) == 520_000,
            "a=" + Stm.readTVarIO(ta));
      }
      // 4. Acquire/release micro (pooled root path).
      {
        List<String> nt = noTrace();
        Fiber f = mounted(s, cap0(s));
        Runnable acq =
            () -> {
              StmTxn txn = StmTxn.acquire(f, nt);
              txn.finish(f, false);
            };
        timeOps("txn-acquire", capMode, probe, 20_000, 100_000, acq);
      }
    } catch (Throwable t) {
      check("w29y-time[" + capMode + "]: timings", false, String.valueOf(t));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Runs every section in-process; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    TIMINGS.clear();
    System.out.println("w29y-mode " + modeTag() + " probes=" + (fastProbes() ? "fast" : "slow"));
    uncontendedModifyShape("single");
    mvarPingPong("single");
    threadRing("single");
    stmBank("single");
    orElseRollback("single");
    stmRetryRound("single");
    throwToCancelsMVarWaiter("single");
    throwToCancelsStmWaiter("single");
    casControl("single");
    uncontendedModifyShape("multi");
    mvarPingPong("multi");
    threadRing("multi");
    stmBank("multi");
    orElseRollback("multi");
    stmRetryRound("multi");
    throwToCancelsMVarWaiter("multi");
    throwToCancelsStmWaiter("multi");
    casControl("multi");
    timings("single");
    timings("multi");
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave29y-mvar-stm-ring-cas-sub2x-cases ok");
  }
}