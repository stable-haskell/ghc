// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Random;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 30 Slot 6B (Class M): weak-memory and scheduler safe-point litmus.
 *
 * <p>Randomized stress schedules (seeded {@link Random}) plus deterministic
 * {@code throwTo} schedule permutations, run in BOTH default and {@code
 * fastRuntime} modes with identical verdicts (the mode only changes which
 * inline path retires the operation; every leg below asserts the same
 * semantic outcome either way).
 *
 * <p>INV-QUAL-007 triad: this file is the regression pin (exact leg names
 * below fail before any fix and pass after) plus the positive (+) valid /
 * boundary legs and the negative (-) refusal / invalid-input legs; see
 * {@code tests/foundation/test_jmm_safepoint_litmus_triad.py}.
 *
 * <ul>
 *   <li>Thunk black-hole claiming and update publication linearizability
 *   across contending capabilities: exactly one {@code tryClaimForTest}
 *   winner per trial, losers never observe {@code UNEVALUATED} afterwards,
 *   and the published indirectee is acquire-visible to every contender
 *   (INV-RTS-001..004, INV-QUAL-003).</li>
 *   <li>Multi-producer/multi-consumer {@code MVar} put/take/readMVar with a
 *   shuffled per-fiber mask ({@code UNMASKED}/{@code MASKED_INTERRUPTIBLE}/
 *   {@code MASKED_UNINTERRUPTIBLE}) interleaving context, plus STM {@code
 *   retry}/{@code orElse} wakeups racing concurrent {@code throwTo} delivery
 *   (INV-RTS-002).</li>
 *   <li>Deterministic {@code throwTo}-vs-park schedule permutations across
 *   all three masks for both {@code MVar}-put and STM-retry parks.</li>
 *   <li>Negative fail-closed/boundary invariants: an asynchronous exception
 *   raised while masked defers until the unmask/interruptible safe point
 *   without corrupting updated CAF/thunk state, STM bank sums, or cell
 *   contents; empty takes fabricate no value; late claims on settled
 *   thunks fail; stale waiter tokens report {@code LOST}.</li>
 *   <li>{@link MaskFrame} push/restore geometry on the explicit Haskell
 *   stack (mask lives on {@link Fiber}, never in Java locals) with
 *   fail-closed mismatched-depth refusal (INV-STACK-002/003).</li>
 * </ul>
 */
public final class JmmSafePointLitmusCheck {
  private JmmSafePointLitmusCheck() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static Fiber mounted(Scheduler sched, Capability cap) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched;
    f.capId = 0;
    f.mountedCap = cap;
    return f;
  }

  private static Fiber bareFiber() {
    return new Fiber(50_000, 1 << 16, false);
  }

  private static void joinGuarded(Thread t, String name) throws InterruptedException {
    t.join(120_000);
    check("jmm:" + name + "-joins", !t.isAlive(), "thread still alive after 120s");
  }

  private static Con conValue(long v) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {v}, new Object[0]);
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "jmm-const-thunk");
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

  public static void main(String[] args) throws Exception {
    failures = 0;
    String mode = System.getProperty("ghcjvm.fastRuntime", "unset");
    System.out.println("jmm-safepoint mode=ghcjvm.fastRuntime:" + mode);
    checkThunkClaimLinearizability();
    checkMpmcMaskedInterleaving();
    checkStmRetryOrElseWakeups();
    checkThrowToSchedulePermutations();
    checkMaskedAsyncDefersWithoutCorruption();
    checkMaskFrameGeometry();
    if (failures != 0) {
      System.exit(1);
    }
    System.out.println("jmm-safepoint-litmus-cases ok");
  }

  // ------------------- Thunk black-hole claim / update linearizability
  //
  // Seeded racing contenders hammer tryClaimForTest on one shared Thunk:
  // exactly one CAS winner, losers never observe UNEVALUATED afterwards,
  // and the winner's release-published indirectee is acquire-visible to
  // every contender. A second single-carrier sub-leg binds a carrier so
  // the claim/publish pair also retires through the carrier lane.

  private static final int THUNK_TRIALS = 40;
  private static final int THUNK_RACERS = 8;

  private static void checkThunkClaimLinearizability() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    Random seed = new Random(0x6B3D9E77L);
    for (int trial = 0; trial < THUNK_TRIALS; trial++) {
      final Con value = conValue(1000L + trial);
      final Thunk t = new Thunk(new ConstBody(value).entry());
      final CountDownLatch gate = new CountDownLatch(1);
      final AtomicInteger winners = new AtomicInteger();
      final AtomicInteger nonUneval = new AtomicInteger();
      final AtomicReference<Throwable> err = new AtomicReference<>();
      final long spinSeed = seed.nextLong();
      List<Thread> threads = new ArrayList<>();
      for (int r = 0; r < THUNK_RACERS; r++) {
        final int id = r;
        Thread th =
            new Thread(
                () -> {
                  try {
                    gate.await();
                    Random rnd = new Random(spinSeed + id * 0x9E3779B9L);
                    for (int q = 0, n = rnd.nextInt(8); q < n; q++) {
                      Thread.yield();
                    }
                    if (t.tryClaimForTest()) {
                      winners.incrementAndGet();
                    } else if (t.stateAcquire() != Thunk.UNEVALUATED) {
                      nonUneval.incrementAndGet();
                    }
                  } catch (Throwable th2) {
                    err.compareAndSet(null, th2);
                  }
                },
                "jmm-claim-" + trial + "-" + r);
        threads.add(th);
      }
      for (Thread th : threads) {
        th.start();
      }
      gate.countDown();
      for (Thread th : threads) {
        joinGuarded(th, "claim-" + trial + "-" + th.getName());
      }
      check("jmm:thunk-noError[" + trial + "]", err.get() == null,
          err.get() == null ? "" : err.get().toString());
      check("jmm:thunk-exactlyOneWinner[" + trial + "]", winners.get() == 1,
          "winners=" + winners.get());
      check("jmm:thunk-losersSeeBlackhole[" + trial + "]",
          nonUneval.get() == THUNK_RACERS - 1,
          "nonUneval=" + nonUneval.get());
      // Late claim before publish still fails: the black hole is owned.
      check("jmm:thunk-lateClaimFails[" + trial + "]", !t.tryClaimForTest(), "");
      t.publish(value);
      check("jmm:thunk-indirect[" + trial + "]",
          t.stateAcquire() == Thunk.INDIRECTION, "state=" + t.stateAcquire());
      check("jmm:thunk-payload[" + trial + "]", value.equals(t.payload()),
          "payload=" + t.payload());
      // Late claim after publish fails closed too.
      check("jmm:thunk-claimAfterPublishFails[" + trial + "]", !t.tryClaimForTest(), "");
    }
    checkThunkSingleCarrierLane();
  }

  private static void checkThunkSingleCarrierLane() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      check("jmm:thunk-carrier-here", RtsSwitchPoints.isSingleCarrierCapability(), "");
      for (int trial = 0; trial < 8; trial++) {
        final Con value = conValue(9000L + trial);
        Thunk t = new Thunk(new ConstBody(value).entry());
        check("jmm:thunk-carrier-claim[" + trial + "]", t.tryClaimForTest(), "");
        check("jmm:thunk-carrier-reclaim[" + trial + "]", !t.tryClaimForTest(), "");
        t.publish(value);
        check("jmm:thunk-carrier-payload[" + trial + "]",
            t.stateAcquire() == Thunk.INDIRECTION && value.equals(t.payload()), "");
      }
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------- MPMC MVar put/take/readMVar under mask interleaving
  //
  // Seeded producers/consumers conserve every value exactly once while each
  // fiber carries a shuffled mask (UNMASKED / MASKED_INTERRUPTIBLE /
  // MASKED_UNINTERRUPTIBLE): the mask is scheduler throwTo context here and
  // must never change cell semantics. Occasional tryRead probes must only
  // ever observe a produced-but-unconsumed value.

  private static void checkMpmcMaskedInterleaving() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    final MVar mv = new MVar();
    final int producers = 3;
    final int perProducer = 1500;
    final int total = producers * perProducer;
    final int[] masks = {
      Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE,
    };
    List<Integer> shuffled = new ArrayList<>();
    for (int i = 0; i < producers * 2; i++) {
      shuffled.add(Integer.valueOf(masks[i % masks.length]));
    }
    Collections.shuffle(shuffled, new Random(0x1F3B5D71L));
    final List<Integer> received = Collections.synchronizedList(new ArrayList<>(total));
    final AtomicReference<Throwable> err = new AtomicReference<>();
    final AtomicLong tryReads = new AtomicLong();
    final CountDownLatch gate = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int p = 0; p < producers; p++) {
      final int base = p * perProducer;
      final int mask = shuffled.get(p).intValue();
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = bareFiber();
                  f.mask = mask;
                  for (int i = 0; i < perProducer; i++) {
                    Integer v = Integer.valueOf(base + i);
                    while (mv.tryPutDirect(f, v) != 1L) {
                      if ((i & 31) == 0) {
                        mv.tryRead(f);
                        tryReads.incrementAndGet();
                      }
                      Thread.yield();
                    }
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "jmm-mpmc-produce" + p);
      threads.add(t);
    }
    for (int c = 0; c < producers; c++) {
      final int mask = shuffled.get(producers + c).intValue();
      Thread t =
          new Thread(
              () -> {
                try {
                  gate.await();
                  Fiber f = bareFiber();
                  f.mask = mask;
                  for (int i = 0; i < perProducer; i++) {
                    for (;;) {
                      mv.tryTake(f);
                      if (f.w[0] == 1L) {
                        break;
                      }
                      if ((i & 31) == 0) {
                        mv.tryRead(f);
                        tryReads.incrementAndGet();
                      }
                      Thread.yield();
                    }
                    received.add((Integer) f.r[0]);
                  }
                } catch (Throwable th) {
                  err.compareAndSet(null, th);
                }
              },
              "jmm-mpmc-consume" + c);
      threads.add(t);
    }
    for (Thread t : threads) {
      t.start();
    }
    gate.countDown();
    for (Thread t : threads) {
      joinGuarded(t, "mpmc-" + t.getName());
    }
    check("jmm:mvar-noError", err.get() == null,
        err.get() == null ? "" : err.get().toString());
    check("jmm:mvar-count", received.size() == total, "got=" + received.size());
    boolean[] seen = new boolean[total];
    boolean dup = false;
    for (int v : received) {
      if (v < 0 || v >= total || seen[v]) {
        dup = true;
        break;
      }
      seen[v] = true;
    }
    boolean all = !dup;
    for (int i = 0; all && i < total; i++) {
      all = seen[i];
    }
    check("jmm:mvar-exactlyOnce", all, "dup=" + dup);
    check("jmm:mvar-quiescent", mv.isEmpty() && mv.waiters() == 0,
        "waiters=" + mv.waiters());
    check("jmm:mvar-probesRan", tryReads.get() > 0, "tryReads=0");
  }

  // ------------------- STM retry / orElse wakeups racing throwTo
  //
  // A waiter parks on retry (flat) or on an orElse whose branches both
  // retry; a committer thread and a throwTo thread then race with a seeded
  // start order. Both terminal states are legal: the commit wins (waiter
  // READY, watches cleared, commit applied and re-observable) or the async
  // wins (waiter deliveringAsync/raised, watches cleared). Stranded
  // watches or a lost commit are never legal (INV-RTS-002).

  private static void checkStmRetryOrElseWakeups() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    Random order = new Random(0x51AB33L);
    int asyncWon = 0;
    int commitWon = 0;
    for (int trial = 0; trial < 12; trial++) {
      final boolean orElseTrial = (trial & 1) == 1;
      final boolean throwerFirst = order.nextBoolean();
      final long wobble = order.nextLong();
      List<String> trace = new ArrayList<>();
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Capability cap = s.caps.get(0);
        final TVar gate = Stm.newTVar(Integer.valueOf(0), trace);
        final TVar alt = Stm.newTVar(Integer.valueOf(0), trace);
        final TVar published = Stm.newTVar(Integer.valueOf(-1), trace);
        final Fiber waiter = s.newFiber(0);
        if (orElseTrial) {
          StmTxn.Outcome o =
              Stm.orElse(
                  waiter,
                  trace,
                  txn -> {
                    int v = ((Integer) txn.read(gate)).intValue();
                    if (v < 1) {
                      Stm.retry();
                    }
                    txn.write(published, Integer.valueOf(7));
                  },
                  txn -> {
                    txn.read(alt);
                    Stm.retry();
                  });
          check("jmm:stm-orelse-parks[" + trial + "]", o == StmTxn.Outcome.RETRY,
              "o=" + o);
        } else {
          StmTxn r = StmTxn.acquire(waiter, trace);
          r.read(gate);
          StmTxn.Outcome o = r.finish(waiter, true);
          check("jmm:stm-retry-parks[" + trial + "]", o == StmTxn.Outcome.RETRY,
              "o=" + o);
        }
        check("jmm:stm-parked[" + trial + "]",
            waiter.state == FiberState.BLOCKED && waiter.blockedOn == gate, "");
        final Fiber writer = s.newFiber(0);
        final Fiber sender = mounted(s, cap);
        final CountDownLatch gate2 = new CountDownLatch(1);
        final AtomicReference<Throwable> err = new AtomicReference<>();
        Thread committer =
            new Thread(
                () -> {
                  try {
                    gate2.await();
                    Random rnd = new Random(wobble);
                    for (int q = 0, n = rnd.nextInt(6); q < n; q++) {
                      Thread.yield();
                    }
                    for (int attempt = 0; attempt < 1000; attempt++) {
                      StmTxn.Outcome o =
                          Stm.atomically(writer, trace, txn -> txn.write(gate,
                              Integer.valueOf(1)));
                      if (o == StmTxn.Outcome.COMMITTED) {
                        return;
                      }
                    }
                    throw new AssertionError("commit never landed");
                  } catch (Throwable th) {
                    err.compareAndSet(null, th);
                  }
                },
                "jmm-commit-" + trial);
        Thread thrower =
            new Thread(
                () -> {
                  try {
                    gate2.await();
                    Random rnd = new Random(~wobble);
                    for (int q = 0, n = rnd.nextInt(6); q < n; q++) {
                      Thread.yield();
                    }
                    s.throwTo(sender, waiter, new HsException(HsException.USER, "jmm"));
                  } catch (Throwable th) {
                    err.compareAndSet(null, th);
                  }
                },
                "jmm-throw-" + trial);
        if (throwerFirst) {
          thrower.start();
          committer.start();
        } else {
          committer.start();
          thrower.start();
        }
        gate2.countDown();
        joinGuarded(committer, "stm-commit-" + trial);
        joinGuarded(thrower, "stm-throw-" + trial);
        check("jmm:stm-noError[" + trial + "]", err.get() == null,
            err.get() == null ? "" : err.get().toString());
        cap.drainInbox();
        boolean watchesClear =
            waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty();
        boolean asyncTookIt = waiter.deliveringAsync || waiter.raised != null;
        check("jmm:stm-watchesClear[" + trial + "]", watchesClear, "");
        check("jmm:stm-unblocked[" + trial + "]", waiter.blockedOn == null,
            "blockedOn=" + waiter.blockedOn);
        if (asyncTookIt) {
          asyncWon++;
        } else {
          commitWon++;
          check("jmm:stm-commitReady[" + trial + "]",
              waiter.state == FiberState.READY, "state=" + waiter.state);
          if (orElseTrial) {
            check("jmm:stm-resumeArmed[" + trial + "]",
                waiter.stmResumeBody != null, "");
            StmTxn.Outcome resumed = Stm.resumeIfPending(waiter);
            check("jmm:stm-resumeCommits[" + trial + "]",
                resumed == StmTxn.Outcome.COMMITTED, "o=" + resumed);
            check("jmm:stm-resumeDisarms[" + trial + "]",
                waiter.stmResumeBody == null
                    && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
                "");
          } else {
            Fiber reader = s.newFiber(0);
            StmTxn audit = StmTxn.acquire(reader, StmTxn.NO_TRACE);
            audit.read(gate);
            audit.write(published, Integer.valueOf(7));
            check("jmm:stm-retryCommits[" + trial + "]",
                audit.finish(reader, false) == StmTxn.Outcome.COMMITTED, "");
          }
          Fiber probe = s.newFiber(0);
          StmTxn audit2 = StmTxn.acquire(probe, StmTxn.NO_TRACE);
          Object seen = audit2.read(published);
          check("jmm:stm-commitVisible[" + trial + "]",
              audit2.finish(probe, false) == StmTxn.Outcome.COMMITTED
                  && Integer.valueOf(7).equals(seen),
              "seen=" + seen);
        }
        // The commit lands exactly once however the race retired.
        Fiber probe2 = s.newFiber(0);
        StmTxn audit3 = StmTxn.acquire(probe2, StmTxn.NO_TRACE);
        Object gv = audit3.read(gate);
        check("jmm:stm-gateCommitted[" + trial + "]",
            audit3.finish(probe2, false) == StmTxn.Outcome.COMMITTED
                && Integer.valueOf(1).equals(gv),
            "gate=" + gv);
      } finally {
        try {
          s.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
      }
    }
    check("jmm:stm-trialsRetired", asyncWon + commitWon == 12,
        "async=" + asyncWon + " commit=" + commitWon);
  }

  // ------------------- deterministic throwTo schedule permutations
  //
  // Every mask (UNMASKED / MASKED_INTERRUPTIBLE / MASKED_UNINTERRUPTIBLE)
  // crossed with both park kinds (MVar-put, STM-retry), executed in a
  // seeded-shuffled order each round: interruptible masks deliver and clear
  // the park; the uninterruptible mask defers ("blocked") with the park
  // intact, then delivers after the unmask (INV-RTS-002).

  private static final int[] PERM_MASKS = {
    Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE,
  };
  private static final String[] PERM_NAMES = {"unmasked", "mi", "mu"};

  private static void checkThrowToSchedulePermutations() {
    RtsSwitchPoints.resetForTests();
    Random rnd = new Random(0xDEC0DED1L);
    for (int round = 0; round < 3; round++) {
      List<Integer> idx = new ArrayList<>();
      for (int k = 0; k < 6; k++) {
        idx.add(Integer.valueOf(k));
      }
      Collections.shuffle(idx, rnd);
      for (int k : idx) {
        int mi = k / 2;
        boolean mvarPark = (k % 2) == 0;
        runThrowToPerm(PERM_MASKS[mi], PERM_NAMES[mi], mvarPark, round);
      }
    }
  }

  private static void runThrowToPerm(int mask, String name, boolean mvarPark, int round) {
    RtsSwitchPoints.resetForTests();
    String tag = "jmm:perm-" + name + "-" + (mvarPark ? "mvar" : "stm") + "-r" + round;
    List<String> trace = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      Fiber waiter;
      MVar mv = null;
      TVar[] six = null;
      if (mvarPark) {
        mv = new MVar();
        Fiber filler = mounted(s, cap);
        filler.r[1] = "jmm-fill";
        check(tag + "-fill", mv.put(filler) == Abi.CONTINUE, "");
        waiter = mounted(s, cap);
        waiter.pushInfo(Stop.frame(0, 1));
        waiter.next = ContinueResume.frame();
        waiter.r[1] = "jmm-value";
        check(tag + "-parks", mv.put(waiter) == Abi.BLOCK && waiter.blockedOn == mv, "");
      } else {
        six = new TVar[6];
        for (int i = 0; i < 6; i++) {
          six[i] = Stm.newTVar(Long.valueOf(i), trace);
        }
        waiter = s.newFiber(0);
        StmTxn r = StmTxn.acquire(waiter, trace);
        for (TVar tv : six) {
          r.read(tv);
        }
        check(tag + "-parks", r.finish(waiter, true) == StmTxn.Outcome.RETRY, "");
        check(tag + "-blocked",
            waiter.state == FiberState.BLOCKED && waiter.blockedOn == six[0], "");
      }
      waiter.mask = mask;
      int watches =
          waiter.stmWatchTokens == null ? 0 : waiter.stmWatchTokens.size();
      Fiber sender = mounted(s, cap);
      String res = s.throwTo(sender, waiter, new HsException(HsException.USER, "jmm"));
      boolean maskedUninterruptible = mask == Abi.MASKED_UNINTERRUPTIBLE;
      if (maskedUninterruptible) {
        check(tag + "-defers", "blocked".equals(res), "res=" + res);
        if (mvarPark) {
          check(tag + "-queued",
              mv.waiters() == 1 && waiter.blockedOn == mv
                  && waiter.state == FiberState.BLOCKED,
              "waiters=" + mv.waiters());
        } else {
          check(tag + "-intact",
              waiter.state == FiberState.BLOCKED && waiter.blockedOn == six[0]
                  && waiter.stmWatchTokens != null
                  && waiter.stmWatchTokens.size() == watches,
              "state=" + waiter.state);
        }
        waiter.mask = Abi.UNMASKED;
        Fiber sender2 = mounted(s, cap);
        String res2 = s.throwTo(sender2, waiter, new HsException(HsException.USER, "jmm2"));
        check(tag + "-delivers-after-unmask", "delivered".equals(res2), "res=" + res2);
      } else {
        check(tag + "-delivers", "delivered".equals(res), "res=" + res);
      }
      check(tag + "-cleared",
          waiter.blockedOn == null
              && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
          "blockedOn=" + waiter.blockedOn);
      if (mvarPark) {
        check(tag + "-cell-quiet", mv.waiters() == 0, "waiters=" + mv.waiters());
      }
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------- negative fail-closed / boundary invariants
  //
  // An asynchronous exception raised while masked defers until the
  // unmask/interruptible safe point without corrupting updated CAF/thunk
  // state, STM bank sums, or cell contents. Empty takes fabricate no
  // value, late claims on settled thunks fail, and stale waiter tokens
  // report LOST (INV-RTS-002/004, INV-QUAL-003 negative leg).

  private static void checkMaskedAsyncDefersWithoutCorruption() {
    RtsSwitchPoints.resetForTests();
    List<String> trace = new ArrayList<>();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      // Settled CAF-style thunk: the fail-closed probes below must not
      // disturb its published indirectee.
      final Con cafValue = conValue(4242L);
      final Thunk caf = new Thunk(new ConstBody(cafValue).entry());
      check("jmm:neg-caf-claim", caf.tryClaimForTest(), "");
      caf.publish(cafValue);
      // STM bank with a fixed sum audited before and after the deferral.
      final TVar[] acc = new TVar[6];
      for (int i = 0; i < 6; i++) {
        acc[i] = Stm.newTVar(Long.valueOf(i), trace);
      }
      // MASKED_UNINTERRUPTIBLE STM park: throwTo defers, watches intact.
      Fiber waiter = s.newFiber(0);
      waiter.mask = Abi.MASKED_UNINTERRUPTIBLE;
      StmTxn r = StmTxn.acquire(waiter, trace);
      for (TVar tv : acc) {
        r.read(tv);
      }
      check("jmm:neg-parks", r.finish(waiter, true) == StmTxn.Outcome.RETRY, "");
      int watches = waiter.stmWatchTokens == null ? 0 : waiter.stmWatchTokens.size();
      Fiber sender = mounted(s, cap);
      String res = s.throwTo(sender, waiter, new HsException(HsException.USER, "jmm"));
      check("jmm:neg-defers", "blocked".equals(res), "res=" + res);
      check("jmm:neg-park-intact",
          waiter.state == FiberState.BLOCKED && waiter.blockedOn == acc[0]
              && waiter.stmWatchTokens != null
              && waiter.stmWatchTokens.size() == watches,
          "state=" + waiter.state);
      check("jmm:neg-caf-intact",
          caf.stateAcquire() == Thunk.INDIRECTION && cafValue.equals(caf.payload()), "");
      Fiber auditor = s.newFiber(0);
      StmTxn audit = StmTxn.acquire(auditor, StmTxn.NO_TRACE);
      long sum = 0L;
      for (TVar tv : acc) {
        sum += ((Long) audit.read(tv)).longValue();
      }
      check("jmm:neg-sum-intact",
          audit.finish(auditor, false) == StmTxn.Outcome.COMMITTED && sum == 15L,
          "sum=" + sum);
      // Unmask: the deferred async now delivers at the safe point.
      waiter.mask = Abi.UNMASKED;
      Fiber sender2 = mounted(s, cap);
      String res2 = s.throwTo(sender2, waiter, new HsException(HsException.USER, "jmm2"));
      check("jmm:neg-delivers-after-unmask", "delivered".equals(res2), "res=" + res2);
      check("jmm:neg-cleared",
          waiter.blockedOn == null
              && (waiter.stmWatchTokens == null || waiter.stmWatchTokens.isEmpty()),
          "blockedOn=" + waiter.blockedOn);
      check("jmm:neg-caf-still-intact",
          caf.stateAcquire() == Thunk.INDIRECTION && cafValue.equals(caf.payload()), "");
      // Empty take fabricates no value.
      MVar empty = new MVar();
      Fiber taker = bareFiber();
      taker.pushInfo(Stop.frame(0, 1));
      taker.next = ContinueResume.frame();
      empty.tryTake(taker);
      check("jmm:neg-empty-take-misses", taker.w[0] != 1L, "w0=" + taker.w[0]);
      check("jmm:neg-empty-stays-empty", empty.isEmpty() && empty.waiters() == 0, "");
      // Stale waiter token reports LOST and the cell keeps working.
      MVar mv = new MVar();
      Fiber filler = mounted(s, cap);
      filler.r[1] = "k1";
      check("jmm:neg-fill", mv.put(filler) == Abi.CONTINUE, "");
      Fiber putter = mounted(s, cap);
      putter.pushInfo(Stop.frame(0, 1));
      putter.next = ContinueResume.frame();
      putter.r[1] = "k2";
      check("jmm:neg-park", mv.put(putter) == Abi.BLOCK && putter.blockedOn == mv, "");
      Object token = putter.waitToken;
      Fiber drain = mounted(s, cap);
      drain.pushInfo(Stop.frame(0, 1));
      drain.next = ContinueResume.frame();
      check("jmm:neg-drain",
          mv.take(drain) == Abi.CONTINUE && "k1".equals(drain.r[0]), "");
      check("jmm:neg-stale-lost", mv.cancel(putter, token) == CancelResult.LOST, "");
      Fiber drain2 = mounted(s, cap);
      drain2.pushInfo(Stop.frame(0, 1));
      drain2.next = ContinueResume.frame();
      check("jmm:neg-cell-works",
          mv.take(drain2) == Abi.CONTINUE && "k2".equals(drain2.r[0])
              && mv.isEmpty() && mv.waiters() == 0,
          "");
    } finally {
      try {
        s.unbindCarrier(0);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------- MaskFrame explicit-stack geometry
  //
  // The mask rides on the explicit Haskell stack (INV-STACK-002/003): push
  // records the previous mask, finishInline with exact depth restores it in
  // BOTH modes, and a mismatched depth fails closed with zero mutation.

  private static void checkMaskFrameGeometry() {
    RtsSwitchPoints.resetForTests();
    Fiber f = bareFiber();
    f.mask = Abi.UNMASKED;
    int base = f.stackDepthRefs();
    check("jmm:mask-push", MaskFrame.push(f, f.mask), "");
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    int depth = f.stackDepthRefs();
    check("jmm:mask-top", f.topInfo() == MaskFrame.frame(), "");
    MaskFrame.finishInline(f, depth, null);
    check("jmm:mask-restored", f.mask == Abi.UNMASKED, "mask=" + f.mask);
    check("jmm:mask-popped", f.stackDepthRefs() == base, "depth=" + f.stackDepthRefs());
    // Mismatched depth: fail closed, zero mutation.
    check("jmm:mask-push2", MaskFrame.push(f, f.mask), "");
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    check("jmm:mask-mismatch-refuses",
        !MaskFrame.finishInline(f, depth + 99, null), "");
    check("jmm:mask-mismatch-intact",
        f.mask == Abi.MASKED_UNINTERRUPTIBLE && f.topInfo() == MaskFrame.frame(),
        "mask=" + f.mask);
    f.popR();
    f.mask = (int) f.popW();
    check("jmm:mask-manual-restore", f.mask == Abi.UNMASKED, "mask=" + f.mask);
  }
}
