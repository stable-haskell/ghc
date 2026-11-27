// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteBuffer;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Batch 41 Slot 6B (Class M): JVM RTS CAF initialization, concurrency, and
 * pinned-memory JMM stress litmus suite (INV-RTS-003, INV-RTS-004,
 * INV-HEAP-002, INV-QUAL-007).
 *
 * <p>INV-RTS-003: CAF state is owned by the RTS. Evaluation, failure, and
 * retry live in {@link CafRegistry} cells and per-fiber handling, never in
 * Java {@code <clinit>} and never as sticky class-initialization failure: a
 * failed CAF throws only to its entering callers, the cell reverts or caches
 * a re-raise closure, and the registry plus classloader stay usable.
 *
 * <p>INV-RTS-004: mutable closure state uses documented
 * {@code VarHandle} release/acquire ordering. Every CAF claim, publish, and
 * revert below goes through the single multiplexed {@code stateOrPayload}
 * slot ({@code compareAndSet} claim, {@code setRelease} publish, {@code
 * getAcquire} observation), so state and payload are atomically one
 * reference and observers never see a torn state/payload pair.
 *
 * <p>INV-HEAP-002: pinned {@code ByteArray#} spans, {@code StablePtr}
 * handles, and FFM segments survive adversarial GC storms while background
 * worker fibers race {@code atomicModifyMutVar#} and {@code casMutVar#};
 * non-moving addresses stay valid across collections and release cleanly
 * after unpin.
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): racing CAF blackholing elects exactly one
 *       winner under {@code VarHandle} CAS; the winner publishes cleanly
 *       with no torn observation; an async abort reverts deterministically
 *       and the retry evaluates exactly once; a two-capability waiter parks
 *       and shares the published value; pinned spans, stable pointers, and
 *       MutVar CAS/aggregate updates stay exact across a GC storm.</li>
 *   <li>{@code -} (negative): fail-closed refusals — conflicting link-stage
 *       state, stale/freed stable pointers and unpinned contents access,
 *       unaligned and negative-offset CAS, and illegal thunk/registry state
 *       transitions all refuse deterministically with clear RTS
 *       exceptions.</li>
 *   <li>regression: the fence-discipline pins this file asserts (single
 *       release publish, single acquire observation, RTS-owned retry) are
 *       mirrored by the Python triad inspecting the CAF code paths.</li>
 * </ul>
 *
 * <p>See Note [Pinned Caf Jmm Litmus Shapes] for the per-leg cell shapes.
 *
 * <p>Output contract: every line printed by {@link #main} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...}. The final
 * summary carries the exact refused-leg count, the single-winner count, and
 * the torn-observation count (always zero).
 */
public final class RtsPinnedCafJmmLitmusCheck {
  private RtsPinnedCafJmmLitmusCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Torn state/payload observations across all reader legs (must stay 0). */
  private static final AtomicLong TORN = new AtomicLong();

  /** Successful single-winner elections (must equal the race-leg count). */
  private static final AtomicInteger WINNERS = new AtomicInteger();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe,
      Class<? extends RuntimeException> kind) {
    try {
      probe.run();
    } catch (RuntimeException e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "fail-closed violation: accepted");
  }

  // Note [Pinned Caf Jmm Litmus Shapes]
  //
  // Every leg below names the exact multiplexed-slot shape it relies on.
  // UNEVAL means the slot holds the unevaluated sentinel, BH(F) an
  // uncontended black hole owned by fiber F, BH(C) a contended black hole,
  // and IND(v) an indirection over value v. Claiming installs BH; publishing
  // installs IND with a single release store; reverting an aborted BH
  // restores UNEVAL; a published raise stays IND over a re-raise closure.
  // No leg ever observes a torn state/payload pair because the slot is a
  // single reference (INV-RTS-004). Pinned legs hold one pinned ByteArray#
  // plus one StablePtr across a GC storm; unpin drops the native view and
  // later contents access refuses fail-closed.

  public static void main(String[] args) throws Exception {
    cafRaceSingleWinner();
    cafWinnerPublishesClean();
    cafReadersNeverTorn();
    cafAsyncAbortRevertsDeterministic();
    cafRevertPublishedIsNoop();
    cafTwoCapWaiterShares();
    cafNoClinitPoisoning();
    pinnedSurvivesGcStorm();
    mutVarCasLinearizesUnderStorm();
    mutVarModifyInstallsUnderStorm();
    stablePtrSurvivesStorm();
    pinnedUnpinReleasesClean();
    negLinkStageConflictRefuses();
    negDoubleBeginStageRefuses();
    negCommitWithoutStageRefuses();
    negNullCafKeyRefuses();
    negStaleStablePtrRefuses();
    negUnpinnedContentsRefuses();
    negUnalignedCasRefuses();
    negNegativeOffsetCasRefuses();
    negLinkWithoutStagingRefuses();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    String mode = isFast() ? "fast" : "default";
    System.out.println("rts-pinned-caf-jmm ok mode=" + mode
        + " passed=" + passed + " refused=" + refused
        + " winners=" + WINNERS.get() + " torn=" + TORN.get());
  }

  private static boolean isFast() {
    return Boolean.getBoolean("ghcjvm.fastRuntime")
        || Boolean.getBoolean("ghcjvm.rts.fastRuntime");
  }

  // ------------------------------------------------------------ scaffolding

  private static Con con(long w) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {w}, new Object[0]);
  }

  private static Fiber newUnqueued(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.remove(f);
    }
    f.yieldToScheduler = false;
    return f;
  }

  /** THUNK body returning a fixed value and counting runs. */
  private static final class ConstBody extends Code {
    private final Info self;
    private final Con value;
    final AtomicInteger runs = new AtomicInteger();

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "pinnedcaf-const");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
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
      this.self = Info.block(this, 0, Abi.FUNCTION, "pinnedcaf-enter", 0, 0, 0, 0);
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

  /**
   * Mid-stack resumption recorder: observes the forced value while the fiber
   * is still running, so fastRuntime teardown divergence on completed
   * fibers cannot skew the cross-mode verdict.
   */
  private static final class ValueRecorder extends Code {
    private final Con expect;
    private final Info self;
    Object got;
    boolean saw;

    ValueRecorder(Con expect) {
      this.expect = expect;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "pinnedcaf-rec", 0, 1, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      saw = got == expect;
      if (!saw) {
        return f.fault("pinnedcaf-rec got non-value r0=" + got);
      }
      f.popR();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ------------------------------------------------------------ CAF race legs

  /**
   * Racing blackholing elects exactly one winner: K threads CAS-claim one
   * UNEVAL CAF cell and precisely one wins (no {@code <clinit>} lock, no
   * partial publication: losers still see UNEVAL-or-BH, never IND).
   */
  private static void cafRaceSingleWinner() throws Exception {
    Con value = con(101);
    Thunk t = Thunk.cafThunk(new ConstBody(value).entry());
    check("caf.race-single-winner: caf bit set", t.isCaf(), "isCaf=false");
    int racers = 8;
    AtomicInteger wins = new AtomicInteger();
    CountDownLatch ready = new CountDownLatch(racers);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int i = 0; i < racers; i++) {
      Thread th = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        if (t.tryClaimForTest()) {
          wins.incrementAndGet();
        }
      });
      threads.add(th);
      th.start();
    }
    boolean gathered = ready.await(30, TimeUnit.SECONDS);
    go.countDown();
    for (Thread th : threads) {
      th.join(30000L);
    }
    boolean joined = threads.stream().noneMatch(Thread::isAlive);
    check("caf.race-single-winner: racers gathered", gathered, "latch timeout");
    check("caf.race-single-winner: racers joined", joined, "join timeout");
    check("caf.race-single-winner: exactly one winner",
        wins.get() == 1, "wins=" + wins.get());
    if (wins.get() == 1) {
      WINNERS.incrementAndGet();
    }
    check("caf.race-single-winner: cell is black hole",
        t.stateAcquire() == Thunk.BLACKHOLE, "state=" + t.stateAcquire());
    t.publish(value);
    check("caf.race-single-winner: winner publishes clean",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire());
  }

  /**
   * The winner's single release publish is observed atomically: concurrent
   * single-acquire readers never see anything but the pre-publish absence
   * or the published value itself (no torn state/payload pair is
   * representable in the single-word slot, and a split state-then-payload
   * read pair must NOT be used here — a publish landing between the two
   * acquires would be miscounted as a tear).
   */
  private static void cafWinnerPublishesClean() throws Exception {
    Con value = con(103);
    Thunk t = Thunk.cafThunk(new ConstBody(value).entry());
    if (!t.tryClaimForTest()) {
      check("caf.winner-publishes-clean: claim", false, "claim failed");
      return;
    }
    int readers = 6;
    int iters = 20000;
    AtomicLong seen = new AtomicLong();
    CountDownLatch ready = new CountDownLatch(readers);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int i = 0; i < readers; i++) {
      Thread th = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        for (int k = 0; k < iters; k++) {
          // Single acquire per iteration: the only atomic observation.
          Object p = t.unwrapWhnfOrNull();
          if (p == value) {
            seen.incrementAndGet();
          } else if (p != null) {
            TORN.incrementAndGet();
          }
        }
      });
      threads.add(th);
      th.start();
    }
    boolean gathered = ready.await(30, TimeUnit.SECONDS);
    go.countDown();
    // Publish while readers are in flight: the release store must land whole.
    t.publish(value);
    for (Thread th : threads) {
      th.join(30000L);
    }
    boolean joined = threads.stream().noneMatch(Thread::isAlive);
    check("caf.winner-publishes-clean: readers gathered", gathered, "latch timeout");
    check("caf.winner-publishes-clean: readers joined", joined, "join timeout");
    check("caf.winner-publishes-clean: no torn observation",
        TORN.get() == 0, "torn=" + TORN.get());
    check("caf.winner-publishes-clean: readers share one value",
        seen.get() > 0 && t.payload() == value, "seen=" + seen.get());
  }

  /**
   * Post-publication acquire readers across capabilities always resolve the
   * identical payload reference (no partial publication survivor).
   */
  private static void cafReadersNeverTorn() throws Exception {
    Con value = con(107);
    Thunk t = Thunk.cafThunk(new ConstBody(value).entry());
    if (!t.tryClaimForTest()) {
      check("caf.readers-never-torn: claim", false, "claim failed");
      return;
    }
    t.publish(value);
    int readers = 8;
    int iters = 25000;
    AtomicLong mismatched = new AtomicLong();
    CountDownLatch ready = new CountDownLatch(readers);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> threads = new ArrayList<>();
    for (int i = 0; i < readers; i++) {
      Thread th = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        for (int k = 0; k < iters; k++) {
          if (t.stateAcquire() != Thunk.INDIRECTION || t.payload() != value) {
            mismatched.incrementAndGet();
          }
        }
      });
      threads.add(th);
      th.start();
    }
    boolean gathered = ready.await(30, TimeUnit.SECONDS);
    go.countDown();
    for (Thread th : threads) {
      th.join(30000L);
    }
    boolean joined = threads.stream().noneMatch(Thread::isAlive);
    check("caf.readers-never-torn: readers gathered", gathered, "latch timeout");
    check("caf.readers-never-torn: readers joined", joined, "join timeout");
    check("caf.readers-never-torn: every read shares one value",
        mismatched.get() == 0, "mismatched=" + mismatched.get());
  }

  /**
   * An async exception during CAF evaluation reverts deterministically: the
   * aborted black hole restores UNEVAL (never a sticky failure), the retry
   * claims and evaluates exactly once, and the registry keeps serving the
   * key throughout.
   */
  private static void cafAsyncAbortRevertsDeterministic() {
    CafRegistry.resetForTests();
    try {
      String key = "pinnedcaf:abort:" + System.nanoTime();
      Con value = con(109);
      ConstBody body = new ConstBody(value);
      Thunk cell = Thunk.cafThunk(body.entry());
      Object resident = CafRegistry.register(key, cell);
      check("caf.async-abort-reverts: first registration wins",
          resident == cell, "resident=" + resident);
      if (!cell.tryClaimForTest()) {
        check("caf.async-abort-reverts: claim", false, "claim failed");
        return;
      }
      // Async abort lands while the body is still running: revert the BH.
      cell.revertBlackhole();
      check("caf.async-abort-reverts: abort restores unevaluated",
          cell.stateAcquire() == Thunk.UNEVALUATED
              && cell.blackholeOwnerAcquire() == null,
          "state=" + cell.stateAcquire());
      check("caf.async-abort-reverts: registry serves key across abort",
          CafRegistry.lookup(key) == cell, "lookup=" + CafRegistry.lookup(key));
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        Fiber owner = newUnqueued(s, 0);
        ValueRecorder rec = new ValueRecorder(value);
        owner.pushInfo(rec.entry());
        cell.installUpdateFrameForTest(owner);
        owner.next = cell.info;
        s.caps.get(0).runq.add(owner);
        s.runUntilIdle();
        check("caf.async-abort-reverts: retry evaluates once",
            body.runs.get() == 1, "runs=" + body.runs.get());
        check("caf.async-abort-reverts: retry publishes shared value",
            cell.stateAcquire() == Thunk.INDIRECTION && rec.saw,
            "state=" + cell.stateAcquire() + " rec=" + rec.got);
      } finally {
        s.unbindCarrier(0);
      }
      check("caf.async-abort-reverts: no sticky failure",
          cell.stateAcquire() == Thunk.INDIRECTION
              && cell.blackholeOwnerAcquire() == null,
          "state=" + cell.stateAcquire());
    } finally {
      CafRegistry.resetForTests();
    }
  }

  /** Reverting a published cell is a deterministic no-op (stays IND). */
  private static void cafRevertPublishedIsNoop() {
    Con value = con(113);
    Thunk t = Thunk.cafThunk(new ConstBody(value).entry());
    if (!t.tryClaimForTest()) {
      check("caf.revert-published-noop: claim", false, "claim failed");
      return;
    }
    t.publish(value);
    t.revertBlackhole();
    check("caf.revert-published-noop: published cell stays indirection",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire());
  }

  /**
   * Deterministic resumption across two capabilities: an owner on cap 0
   * publishes while a waiter parked from cap 1 resumes with the identical
   * value (cross-capability wake, no lost wakeup, no {@code <clinit>}).
   */
  private static void cafTwoCapWaiterShares() {
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    s.bindCarrier(1);
    try {
      Con value = con(127);
      Thunk t = Thunk.cafThunk(new ConstBody(value).entry());
      if (!t.tryClaimForTest()) {
        check("caf.two-cap-waiter-shares: claim", false, "claim failed");
        return;
      }
      Fiber waiter = s.newFiber(1);
      Fiber owner = s.newFiber(0);
      ValueRecorder ownerRec = new ValueRecorder(value);
      ValueRecorder waiterRec = new ValueRecorder(value);
      owner.pushInfo(ownerRec.entry());
      t.installUpdateFrameForTest(owner);
      owner.next = t.info;
      waiter.pushInfo(waiterRec.entry());
      waiter.next = new EnterThunk(t).entry();
      boolean stepped = s.stepCapability(1);
      check("caf.two-cap-waiter-shares: cap-1 waiter parks",
          stepped && waiter.blockedOn == t, "blockedOn=" + waiter.blockedOn);
      s.runUntilIdle();
      check("caf.two-cap-waiter-shares: owner publishes",
          t.stateAcquire() == Thunk.INDIRECTION
              && owner.state == FiberState.DONE && ownerRec.saw,
          "state=" + t.stateAcquire() + " owner=" + owner.state
              + " rec=" + ownerRec.got);
      check("caf.two-cap-waiter-shares: waiter shares value",
          waiter.state == FiberState.DONE && waiterRec.saw
              && waiter.blockedOn == null,
          "state=" + waiter.state + " rec=" + waiterRec.got);
    } finally {
      for (int c = 0; c < 2; c++) {
        try {
          s.unbindCarrier(c);
        } catch (IllegalStateException ignored) {
          // Auto-bound carriers release themselves; never-bound is a no-op.
        }
      }
    }
  }

  /**
   * INV-RTS-003: no {@code <clinit>} poisoning — after staging churn the
   * classloader stays alive and the registry keeps serving fresh keys.
   */
  private static void cafNoClinitPoisoning() {
    CafRegistry.resetForTests();
    try {
      CafRegistry.beginLinkStage();
      try {
        CafRegistry.register("pinnedcaf:staged:" + System.nanoTime(),
            Thunk.cafThunk(new ConstBody(con(131)).entry()));
      } finally {
        CafRegistry.abortLinkStageIfActive();
      }
      check("caf.no-clinit-poisoning: staged abort leaves registry usable",
          CafRegistry.lookup("pinnedcaf:absent") == null, "leaked staged key");
      boolean loadOk;
      try {
        loadOk = Class.forName("ghcjvm.rts.Con") != null;
      } catch (ClassNotFoundException e) {
        loadOk = false;
      }
      check("caf.no-clinit-poisoning: classloader alive", loadOk, "Con unloadable");
      Object fresh = CafRegistry.register("pinnedcaf:fresh:" + System.nanoTime(),
          Thunk.cafThunk(new ConstBody(con(137)).entry()));
      check("caf.no-clinit-poisoning: registry serves new keys", fresh != null,
          "fresh=null");
    } finally {
      CafRegistry.resetForTests();
    }
  }

  // ------------------------------------------------------------ pinned / GC legs

  /** Churn the heap hard: garbage plus explicit collections across GCs. */
  private static void gcStorm(int rounds) {
    for (int r = 0; r < rounds; r++) {
      for (int k = 0; k < 40; k++) {
        byte[] garbage = new byte[65536];
        garbage[0] = (byte) r;
        garbage[garbage.length - 1] = (byte) k;
        if (garbage[0] == (byte) 0x7f && garbage[63] == (byte) 0x7f) {
          System.out.print("");
        }
      }
      System.gc();
    }
  }

  /**
   * Pinned spans survive an adversarial GC storm: the pattern, the pinned
   * {@link Addr}, and the pre-storm native view all stay valid while worker
   * fibers race MutVar updates.
   */
  private static void pinnedSurvivesGcStorm() throws Exception {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(256);
    try {
      for (long i = 0; i < 256; i++) {
        ByteArrayOps.writeWord8(ba, i, (i * 31 + 7) & 0xff);
      }
      ByteBuffer view = ba.pin();
      Addr addr = ByteArrayOps.mutableByteArrayContents(ba);
      check("pinned.survives-gc-storm: pinned at birth",
          ByteArrayOps.isPinned(ba) == 1, "isPinned=0");
      MutVar mv = new MutVar(0L);
      AtomicLong updates = new AtomicLong();
      CountDownLatch stop = new CountDownLatch(1);
      List<Thread> workers = new ArrayList<>();
      for (int w = 0; w < 4; w++) {
        Thread th = new Thread(() -> {
          while (stop.getCount() > 0) {
            Object[] pair = MutVar.modify(mv, con(139));
            if (pair != null && pair.length == 2) {
              updates.incrementAndGet();
            }
          }
        });
        workers.add(th);
        th.start();
      }
      try {
        gcStorm(12);
      } finally {
        stop.countDown();
      }
      for (Thread th : workers) {
        th.join(30000L);
      }
      boolean joined = workers.stream().noneMatch(Thread::isAlive);
      check("pinned.survives-gc-storm: workers joined", joined, "join timeout");
      check("pinned.survives-gc-storm: mutvar updates installed",
          updates.get() > 0, "updates=0");
      boolean patternIntact = true;
      for (long i = 0; i < 256; i++) {
        if (ByteArrayOps.indexWord8(ba, i) != ((i * 31 + 7) & 0xff)) {
          patternIntact = false;
          break;
        }
      }
      check("pinned.survives-gc-storm: guest pattern intact",
          patternIntact, "pattern corrupted");
      boolean addrIntact = true;
      for (long i = 0; i < 256; i += 37) {
        if ((addr.readInt8Off(i) & 0xff) != ((i * 31 + 7) & 0xff)) {
          addrIntact = false;
          break;
        }
      }
      check("pinned.survives-gc-storm: pinned addr valid across collections",
          addrIntact, "addr read mismatch");
      boolean viewIntact = true;
      for (int i = 0; i < 256; i += 41) {
        if ((view.get(i) & 0xff) != ((i * 31 + 7) & 0xff)) {
          viewIntact = false;
          break;
        }
      }
      check("pinned.survives-gc-storm: native view valid across collections",
          viewIntact, "view read mismatch");
    } finally {
      ba.unpin();
    }
  }

  /**
   * {@code casMutVar#} linearizes under a GC storm: racing increments land
   * exactly, no lost update, no torn counter.
   */
  private static void mutVarCasLinearizesUnderStorm() throws Exception {
    MutVar mv = new MutVar(0L);
    int threads = 6;
    int perThread = 300;
    CountDownLatch ready = new CountDownLatch(threads);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> workers = new ArrayList<>();
    for (int w = 0; w < threads; w++) {
      Thread th = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        for (int k = 0; k < perThread; k++) {
          for (;;) {
            Long cur = (Long) mv.read();
            if (mv.cas(cur, cur + 1)) {
              break;
            }
          }
        }
      });
      workers.add(th);
      th.start();
    }
    boolean gathered = ready.await(30, TimeUnit.SECONDS);
    go.countDown();
    gcStorm(4);
    for (Thread th : workers) {
      th.join(30000L);
    }
    boolean joined = workers.stream().noneMatch(Thread::isAlive);
    check("mutvar.cas-linearizes: racers gathered", gathered, "latch timeout");
    check("mutvar.cas-linearizes: racers joined", joined, "join timeout");
    check("mutvar.cas-linearizes: counter exact",
        mv.read().equals((long) threads * perThread), "counter=" + mv.read());
    // compareAndExchange witness shape: matching swap returns the witness.
    Object w0 = mv.compareAndExchange(mv.read(), 1L << 40);
    check("mutvar.cas-linearizes: exchange witness exact",
        w0.equals((long) threads * perThread) && mv.read().equals(1L << 40),
        "witness=" + w0 + " cell=" + mv.read());
  }

  /**
   * {@code atomicModifyMutVar#} installs exactly one thunk per call under
   * contention: every call returns its pair, never an exception.
   */
  private static void mutVarModifyInstallsUnderStorm() throws Exception {
    MutVar mv = new MutVar(con(149));
    int threads = 4;
    int perThread = 200;
    AtomicLong installed = new AtomicLong();
    AtomicLong failed = new AtomicLong();
    CountDownLatch ready = new CountDownLatch(threads);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> workers = new ArrayList<>();
    for (int w = 0; w < threads; w++) {
      Thread th = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        for (int k = 0; k < perThread; k++) {
          try {
            Object[] pair = MutVar.modify2(mv, con(151));
            if (pair != null && pair.length == 2 && pair[1] instanceof Thunk) {
              installed.incrementAndGet();
            } else {
              failed.incrementAndGet();
            }
          } catch (RuntimeException e) {
            failed.incrementAndGet();
          }
        }
      });
      workers.add(th);
      th.start();
    }
    boolean gathered = ready.await(30, TimeUnit.SECONDS);
    go.countDown();
    gcStorm(3);
    for (Thread th : workers) {
      th.join(30000L);
    }
    boolean joined = workers.stream().noneMatch(Thread::isAlive);
    check("mutvar.modify-installs: racers gathered", gathered, "latch timeout");
    check("mutvar.modify-installs: racers joined", joined, "join timeout");
    check("mutvar.modify-installs: every call installs exactly once",
        installed.get() == (long) threads * perThread && failed.get() == 0,
        "installed=" + installed.get() + " failed=" + failed.get());
  }

  /**
   * StablePtr handles survive collections and free exactly once
   * (INV-HEAP-002 registered roots).
   */
  private static void stablePtrSurvivesStorm() {
    Con payload = con(157);
    Object carrier = StablePtrOps.make(payload);
    gcStorm(6);
    Object back = StablePtrOps.deRef(carrier);
    check("stableptr.survives-storm: handle valid across collections",
        back == payload, "derefed=" + back);
    check("stableptr.survives-storm: identity compare",
        StablePtrOps.equal(carrier, carrier) == 1
            && StablePtrOps.equal(carrier, StablePtrOps.make(payload)) == 0,
        "equal mismatch");
    StablePtrOps.free(carrier);
    final Object freed = carrier;
    checkRefused("stableptr.survives-storm: freed deref refuses",
        () -> StablePtrOps.deRef(freed), IllegalStateException.class);
  }

  /**
   * Unpin releases cleanly: heap bytes preserved, pinned flag dropped, and
   * later contents access refuses fail-closed.
   */
  private static void pinnedUnpinReleasesClean() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(64);
    for (long i = 0; i < 64; i++) {
      ByteArrayOps.writeWord8(ba, i, i + 1);
    }
    ba.pin();
    check("pinned.unpin-releases-clean: pinned while live",
        ByteArrayOps.isPinned(ba) == 1, "isPinned=0");
    ba.unpin();
    check("pinned.unpin-releases-clean: flag dropped",
        ByteArrayOps.isPinned(ba) == 0, "still pinned");
    boolean bytesIntact = true;
    for (long i = 0; i < 64; i++) {
      if (ByteArrayOps.indexWord8(ba, i) != i + 1) {
        bytesIntact = false;
        break;
      }
    }
    check("pinned.unpin-releases-clean: heap bytes preserved",
        bytesIntact, "bytes lost on unpin");
    final ByteArray frozen = ba;
    checkRefused("pinned.unpin-releases-clean: contents after unpin refuses",
        () -> ByteArrayOps.mutableByteArrayContents(frozen),
        IllegalStateException.class);
  }

  // ------------------------------------------------------------ negative legs

  /**
   * A link-stage key racing a different committed object refuses instead of
   * aliasing, and the conflict discards staged state without poisoning the
   * resident (sticky-state rejection).
   */
  private static void negLinkStageConflictRefuses() throws Exception {
    CafRegistry.resetForTests();
    try {
      String key = "pinnedcaf:conflict:" + System.nanoTime();
      Thunk stagedCell = Thunk.cafThunk(new ConstBody(con(163)).entry());
      Thunk residentCell = Thunk.cafThunk(new ConstBody(con(167)).entry());
      // Staging is thread-local: the stager holds its registration aside
      // while a concurrent publisher commits a different object for the
      // same key; the later commit refuses instead of aliasing.
      CountDownLatch staged = new CountDownLatch(1);
      CountDownLatch published = new CountDownLatch(1);
      AtomicInteger conflicts = new AtomicInteger();
      Thread stager = new Thread(() -> {
        CafRegistry.beginLinkStage();
        try {
          CafRegistry.register(key, stagedCell);
          staged.countDown();
          try {
            published.await(30, TimeUnit.SECONDS);
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
          }
          try {
            CafRegistry.commitLinkStage();
          } catch (IllegalStateException e) {
            conflicts.incrementAndGet();
          }
        } finally {
          CafRegistry.abortLinkStageIfActive();
        }
      });
      stager.start();
      boolean stagedOk = staged.await(30, TimeUnit.SECONDS);
      Object resident = CafRegistry.register(key, residentCell);
      published.countDown();
      stager.join(30000L);
      boolean joined = !stager.isAlive();
      check("neg.link-stage-conflict: staged aside", stagedOk, "latch timeout");
      check("neg.link-stage-conflict: resident published",
          resident == residentCell, "resident=" + resident);
      check("neg.link-stage-conflict: stager joined", joined, "join timeout");
      check("neg.link-stage-conflict: conflicting commit refuses",
          conflicts.get() == 1, "conflicts=" + conflicts.get());
      if (conflicts.get() == 1) {
        refused++;
        System.out.println("ok neg.link-stage-conflict refused=IllegalStateException");
      }
      check("neg.link-stage-conflict: resident untouched by conflict",
          CafRegistry.lookup(key) == residentCell,
          "lookup=" + CafRegistry.lookup(key));
    } finally {
      CafRegistry.resetForTests();
    }
  }

  /** Link stages do not nest: a second begin refuses deterministically. */
  private static void negDoubleBeginStageRefuses() {
    CafRegistry.resetForTests();
    try {
      CafRegistry.beginLinkStage();
      try {
        checkRefused("neg.double-begin-stage",
            CafRegistry::beginLinkStage, IllegalStateException.class);
      } finally {
        CafRegistry.abortLinkStageIfActive();
      }
    } finally {
      CafRegistry.resetForTests();
    }
  }

  /** Committing with no active stage refuses deterministically. */
  private static void negCommitWithoutStageRefuses() {
    CafRegistry.resetForTests();
    try {
      checkRefused("neg.commit-without-stage",
          CafRegistry::commitLinkStage, IllegalStateException.class);
    } finally {
      CafRegistry.resetForTests();
    }
  }

  /** Null CAF keys refuse instead of poisoning the registry. */
  private static void negNullCafKeyRefuses() {
    CafRegistry.resetForTests();
    try {
      checkRefused("neg.null-caf-key",
          () -> CafRegistry.RUNTIME.putIfAbsent(null,
              Thunk.cafThunk(new ConstBody(con(173)).entry())),
          IllegalArgumentException.class);
    } finally {
      CafRegistry.resetForTests();
    }
  }

  /** A freed StablePtr is stale: deref and double-free both refuse. */
  private static void negStaleStablePtrRefuses() {
    Object carrier = StablePtrOps.make(con(179));
    StablePtrOps.free(carrier);
    final Object freed = carrier;
    checkRefused("neg.stale-stableptr-deref",
        () -> StablePtrOps.deRef(freed), IllegalStateException.class);
    checkRefused("neg.stale-stableptr-double-free",
        () -> StablePtrOps.free(freed), IllegalStateException.class);
  }

  /** Contents access on unpinned or wrong-frozen arrays refuses fail-closed. */
  private static void negUnpinnedContentsRefuses() {
    ByteArray plain = ByteArrayOps.newByteArray(16);
    try {
      final ByteArray unpinned = plain;
      checkRefused("neg.unpinned-mutable-contents",
          () -> ByteArrayOps.mutableByteArrayContents(unpinned),
          IllegalStateException.class);
      ByteArray frozen = ByteArrayOps.freeze(ByteArrayOps.newPinnedByteArray(16));
      final ByteArray frozenFinal = frozen;
      checkRefused("neg.frozen-mutable-contents",
          () -> ByteArrayOps.mutableByteArrayContents(frozenFinal),
          IllegalStateException.class);
      checkRefused("neg.mutable-immutable-contents",
          () -> ByteArrayOps.byteArrayContents(unpinned),
          IllegalStateException.class);
    } finally {
      plain.unpin();
    }
  }

  /** Unaligned CAS lanes refuse instead of tearing across envelope covers. */
  private static void negUnalignedCasRefuses() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(32);
    try {
      final ByteArray target = ba;
      checkRefused("neg.unaligned-cas-word",
          () -> target.casWord(4, 0L, 1L), IndexOutOfBoundsException.class);
      checkRefused("neg.unaligned-cas-int32",
          () -> target.casInt32(2, 0, 1), IndexOutOfBoundsException.class);
      checkRefused("neg.unaligned-cas-int64",
          () -> target.casInt64(2, 0L, 1L), IndexOutOfBoundsException.class);
    } finally {
      ba.unpin();
    }
  }

  /** Negative and out-of-range CAS offsets refuse deterministically. */
  private static void negNegativeOffsetCasRefuses() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(32);
    try {
      final ByteArray target = ba;
      checkRefused("neg.negative-offset-cas",
          () -> target.casWord(-8, 0L, 1L), IndexOutOfBoundsException.class);
      checkRefused("neg.negative-offset-read",
          () -> ByteArrayOps.indexWord8(target, -1),
          IndexOutOfBoundsException.class);
      checkRefused("neg.overrun-cas",
          () -> target.casWord(32, 0L, 1L), IndexOutOfBoundsException.class);
    } finally {
      ba.unpin();
    }
  }

  /**
   * Linking a waiter without park staging refuses: no silent queue entry,
   * no lost wakeup later.
   */
  private static void negLinkWithoutStagingRefuses() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Thunk t = Thunk.cafThunk(new ConstBody(con(181)).entry());
      if (!t.tryClaimForTest()) {
        check("neg.link-without-staging: claim", false, "claim failed");
        return;
      }
      Fiber f = newUnqueued(s, 0);
      final Fiber waiter = f;
      final Thunk cell = t;
      checkRefused("neg.link-without-staging",
          () -> cell.link(waiter, null), IllegalStateException.class);
      cell.revertBlackhole();
    } finally {
      s.unbindCarrier(0);
    }
  }
}
