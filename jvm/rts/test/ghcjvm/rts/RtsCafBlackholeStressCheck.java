// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Batch 31 Slot 6C (Class M) CAF ownership / black-hole re-entrancy /
 * {@code noDuplicate#} stress (INV-RTS-001..004, INV-STACK-001..005).
 *
 * <p>Verifies, identically in default and {@code -Dghcjvm.fastRuntime=true}
 * modes (the mode is fixed at JVM launch; this class reads no system
 * properties or flags itself):
 *
 * <ul>
 *   <li>INV-RTS-003: CAF evaluation failures throw only to the entering
 *       callers and retry safely under RTS ownership. No
 *       {@code ExceptionInInitializerError} or sticky classloader poisoning
 *       is possible: failures are per-fiber {@link HsException}s, the cell
 *       reverts to {@link Thunk#UNEVALUATED} (or caches a re-raise closure),
 *       and the registry plus classloader stay usable.</li>
 *   <li>Concurrent multi-capability thunk claim and black-hole waiter queues:
 *       exactly one claimant wins ({@code noDuplicate#} single evaluation),
 *       every parked waiter wakes exactly once, and every waiter resumes to
 *       the same published value deterministically across capabilities.</li>
 *   <li>Re-entrant black-hole self-cycles raise {@code <<loop>>}
 *       ({@link RtsExceptions#nonTermination}) to the owner instead of
 *       parking, and async {@code throwTo} held under mask defers, then
 *       delivers exactly once after unmasking without stranding queues.</li>
 *   <li>Fail-closed negative legs: {@link Thunk#link} without park staging,
 *       reverting a published cell, double link-stage entry, commit/abort
 *       without a stage, null CAF registration, conflicting link-stage
 *       commits, and double CAF registration all refuse deterministically
 *       without touching live state.</li>
 * </ul>
 *
 * <p>See Note [Caf Blackhole Stress Shapes] for the per-leg cell shapes.
 */
public final class RtsCafBlackholeStressCheck {
  private RtsCafBlackholeStressCheck() {}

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

  // Note [Caf Blackhole Stress Shapes]
  //
  // Every leg below names the exact multiplexed-slot shape it relies on.
  // UNEVAL means the slot holds the unevaluated sentinel, BH(F) an
  // uncontended black hole owned by fiber F, BH(C) a contended black hole,
  // and IND(v) an indirection over value v. Claiming installs BH; publishing
  // installs IND; synchronous failure reverts to UNEVAL (or caches a
  // re-raise closure); no leg ever observes a torn state/payload pair
  // because the slot is a single reference (R3F-4, INV-RTS-004).

  public static void main(String[] args) throws Exception {
    cafEvalThrowsToCallers();
    cafNoClinitPoisoning();
    cafRetryReraiseSafe();
    cafWaiterSharesAfterPublish();
    claimContendedSingleWinner();
    claimWaitQueueWakesOnce();
    capTwoCapDeterministicResumption();
    bhSelfCycleNonTermination();
    bhRetryAfterLoopClean();
    asyncUnmaskedBhInterrupt();
    asyncMaskedDefersUnmaskDeliversOnce();
    negLinkWithoutStagingRefuses();
    negRevertPublishedIsNoop();
    negDoubleLinkStageRefuses();
    negCommitWithoutStageRefuses();
    negNullCafRegistrationRefuses();
    negDoubleCafCommitConflicts();
    negDoubleRegisterKeepsResident();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("rts-caf-bh-stress-cases " + passed);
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
      this.self = Info.thunk(this, 0, "cafstress-const");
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

  /** THUNK body raising a synchronous USER exception and counting runs. */
  private static final class RaiseBody extends Code {
    private final Info self;
    private final Object tag;
    final AtomicInteger runs = new AtomicInteger();

    RaiseBody(Object tag) {
      this.tag = tag;
      this.self = Info.thunk(this, 0, "cafstress-raise");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      return f.raise(new HsException(HsException.USER, tag));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * THUNK body that re-enters its own cell on the first run (self-cycle)
   * and returns a value on later runs (clean retry).
   */
  private static final class ReenterBody extends Code {
    private final Info self;
    private final AtomicReference<Thunk> cell = new AtomicReference<>();
    private final Con value;
    final AtomicInteger runs = new AtomicInteger();

    ReenterBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "cafstress-reenter");
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      if (runs.getAndIncrement() == 0) {
        f.r[0] = cell.get();
        return Abi.ENTER;
      }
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
      this.self = Info.block(this, 0, Abi.FUNCTION, "cafstress-enter", 0, 0, 0, 0);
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

  /** Catch handler recording the caught value; MI/UNMASKED mask as pushed. */
  private static final class RecordHandler extends Code {
    Info self;
    Object got;
    int count;

    RecordHandler(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      count++;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Mid-stack resumption recorder: observes the forced value while the fiber
   * is still running. Scheduler-driven completion clears the completed
   * fiber's {@code r0} under {@code fastRuntime} (pre-existing teardown
   * divergence, also visible in {@code BlackholeHelloCheck} hello-share
   * under fast mode), so cross-mode resumption is pinned here — identically
   * in both modes — instead of on the post-completion register.
   */
  private static final class ValueRecorder extends Code {
    private final Con expect;
    private final Info self;
    Object got;
    boolean saw;

    ValueRecorder(Con expect) {
      this.expect = expect;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "cafstress-rec", 0, 1, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      saw = got == expect;
      if (!saw) {
        return f.fault("cafstress-rec got non-value r0=" + got);
      }
      f.popR();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class DoneBody extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "cafstress-done", 0, 0, 0, 0);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Catch handlers observe the thrown Haskell value: {@code USER} delivers
   * {@link HsException#payload()} to the handler (the fiber-level raise
   * itself stays an {@link HsException}, visible via {@code Fiber.raised}
   * when uncaught). See {@code CatchFrame} USER-delivery documentation.
   */
  private static boolean isUserPayload(Object got, Object tag) {
    return Objects.equals(got, tag);
  }

  // ------------------------------------------------------------ CAF legs

  /**
   * INV-RTS-003: a failing CAF body throws only to the entering caller as
   * a catchable HsException — never an ExceptionInInitializerError — and the
   * cell is not left stranded BLACKHOLE.
   */
  private static void cafEvalThrowsToCallers() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      RaiseBody body = new RaiseBody("caf-boom");
      Thunk caf = Thunk.cafThunk(body.entry());
      check("caf.eval-throws-to-callers: caf bit set", caf.isCaf(), "isCaf=false");
      RecordHandler handler = new RecordHandler("caf-h");
      Fiber owner = s.newFiber(0);
      CatchFrame.push(owner, handler.self, Abi.UNMASKED);
      owner.next = new EnterThunk(caf).entry();
      s.runUntilIdle();
      check("caf.eval-throws-to-callers: caller sees thrown value",
          isUserPayload(handler.got, "caf-boom") && handler.count == 1,
          "got=" + handler.got + " count=" + handler.count);
      Fiber bare = s.newFiber(0);
      bare.next = new EnterThunk(caf).entry();
      s.runUntilIdle();
      Object raised = bare.raised;
      check("caf.eval-throws-to-callers: uncaught raise stays HsException",
          raised instanceof HsException h
              && HsException.USER.equals(h.tag())
              && Objects.equals(h.payload(), "caf-boom"),
          "raised=" + raised);
      check("caf.eval-throws-to-callers: no EIIE leak",
          !(handler.got instanceof ExceptionInInitializerError),
          "got=" + handler.got);
      check("caf.eval-throws-to-callers: cell not stranded",
          caf.stateAcquire() != Thunk.BLACKHOLE && caf.blackholeOwnerAcquire() == null,
          "state=" + caf.stateAcquire());
      check("caf.eval-throws-to-callers: owner done clean",
          owner.state == FiberState.DONE && owner.faultMessage() == null,
          "state=" + owner.state + " fault=" + owner.faultMessage());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * INV-RTS-003: after a CAF failure the classloader is unpoisoned — fresh
   * classes load and the registry keeps serving new keys; the failed cell
   * stays registered under RTS ownership for a safe retry.
   */
  private static void cafNoClinitPoisoning() {
    CafRegistry.resetForTests();
    try {
      String key = "cafstress:poison:" + System.nanoTime();
      RaiseBody body = new RaiseBody("caf-poison");
      Thunk cell = Thunk.cafThunk(body.entry());
      Object resident = CafRegistry.register(key, cell);
      check("caf.no-clinit-poisoning: first registration wins", resident == cell,
          "resident=" + resident);
      Scheduler s = new Scheduler(1);
      s.bindCarrier(0);
      try {
        RecordHandler handler = new RecordHandler("caf-poison-h");
        Fiber owner = s.newFiber(0);
        CatchFrame.push(owner, handler.self, Abi.UNMASKED);
        owner.next = new EnterThunk(cell).entry();
        s.runUntilIdle();
        check("caf.no-clinit-poisoning: failure is thrown value",
            isUserPayload(handler.got, "caf-poison"), "got=" + handler.got);
      } finally {
        s.unbindCarrier(0);
      }
      check("caf.no-clinit-poisoning: cell still registered",
          CafRegistry.lookup(key) == cell, "lookup=" + CafRegistry.lookup(key));
      boolean loadOk;
      try {
        loadOk = Class.forName("ghcjvm.rts.Con") != null;
      } catch (ClassNotFoundException e) {
        loadOk = false;
      }
      check("caf.no-clinit-poisoning: classloader alive", loadOk, "Con unloadable");
      Object fresh = CafRegistry.register("cafstress:fresh:" + System.nanoTime(),
          Thunk.cafThunk(new ConstBody(con(7)).entry()));
      check("caf.no-clinit-poisoning: registry serves new keys", fresh != null,
          "fresh=null");
    } finally {
      CafRegistry.resetForTests();
    }
  }

  /**
   * A re-entered failed CAF deterministically re-raises to its caller
   * (cached failure or body rerun) — retry never hangs, never wedges the
   * cell, never escapes as a classloader error.
   */
  private static void cafRetryReraiseSafe() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      RaiseBody body = new RaiseBody("caf-retry");
      Thunk caf = Thunk.cafThunk(body.entry());
      for (int round = 0; round < 2; round++) {
        RecordHandler handler = new RecordHandler("caf-retry-h" + round);
        Fiber owner = s.newFiber(0);
        CatchFrame.push(owner, handler.self, Abi.UNMASKED);
        owner.next = new EnterThunk(caf).entry();
        s.runUntilIdle();
        check("caf.retry-reraise-safe: re-raises to caller",
            isUserPayload(handler.got, "caf-retry") && handler.count == 1,
            "round=" + round + " got=" + handler.got);
      }
      check("caf.retry-reraise-safe: cell never stranded",
          caf.stateAcquire() != Thunk.BLACKHOLE && caf.blackholeOwnerAcquire() == null,
          "state=" + caf.stateAcquire());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Waiter parked on a claimed CAF black hole shares the published value
   * after the owner finishes (deterministic resumption, no lost wakeup).
   */
  private static void cafWaiterSharesAfterPublish() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con(42);
      Thunk caf = Thunk.cafThunk(new ConstBody(value).entry());
      if (!caf.tryClaimForTest()) {
        check("caf.waiter-shares-after-publish: claim", false, "claim failed");
        return;
      }
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      ValueRecorder ownerRec = new ValueRecorder(value);
      ValueRecorder waiterRec = new ValueRecorder(value);
      owner.pushInfo(ownerRec.entry());
      caf.installUpdateFrameForTest(owner);
      owner.next = caf.info;
      waiter.pushInfo(waiterRec.entry());
      waiter.next = new EnterThunk(caf).entry();
      boolean parked = s.stepCapability(0);
      check("caf.waiter-shares-after-publish: waiter parks",
          parked && waiter.blockedOn == caf, "blockedOn=" + waiter.blockedOn);
      s.runUntilIdle();
      check("caf.waiter-shares-after-publish: owner publishes",
          caf.stateAcquire() == Thunk.INDIRECTION
              && owner.state == FiberState.DONE && ownerRec.saw,
          "state=" + caf.stateAcquire() + " owner=" + owner.state
              + " rec=" + ownerRec.got);
      check("caf.waiter-shares-after-publish: waiter shares value",
          waiter.state == FiberState.DONE && waiterRec.saw
              && waiter.blockedOn == null,
          "state=" + waiter.state + " rec=" + waiterRec.got);
    } finally {
      s.unbindCarrier(0);
    }
  }

  // ------------------------------------------------------------ claim legs

  /**
   * {@code noDuplicate#} single-evaluation guarantee: K racing carriers CAS
   * on one UNEVAL cell and exactly one wins the claim.
   */
  private static void claimContendedSingleWinner() throws Exception {
    Con value = con(11);
    Thunk t = new Thunk(new ConstBody(value).entry());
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
    check("claim.contended-single-winner: racers gathered", gathered, "latch timeout");
    check("claim.contended-single-winner: racers joined", joined, "join timeout");
    check("claim.contended-single-winner: exactly one winner",
        wins.get() == 1, "wins=" + wins.get());
    check("claim.contended-single-winner: cell is black hole",
        t.stateAcquire() == Thunk.BLACKHOLE, "state=" + t.stateAcquire());
    t.publish(value);
    check("claim.contended-single-winner: winner publishes shared value",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire());
  }

  /**
   * Every waiter parked on a contended black hole wakes exactly once on
   * publish and every waiter observes the same value (wakeup queue, no
   * lost wakeup, no double delivery).
   */
  private static void claimWaitQueueWakesOnce() {
    Scheduler s = new Scheduler(1);
    Con value = con(13);
    Thunk t = new Thunk(new ConstBody(value).entry());
    if (!t.tryClaimForTest()) {
      check("claim.wait-queue-wakes-once: claim", false, "claim failed");
      return;
    }
    int waiters = 4;
    List<Fiber> parked = new ArrayList<>();
    for (int i = 0; i < waiters; i++) {
      Fiber f = newUnqueued(s, 0);
      f.scheduler = null;
      f.next = new EnterThunk(t).entry();
      int st = Dispatcher.run(f);
      if (!(st == Abi.BLOCK && f.blockedOn == t)) {
        check("claim.wait-queue-wakes-once: waiter " + i + " parks",
            false, "st=" + st + " blockedOn=" + f.blockedOn);
        return;
      }
      parked.add(f);
    }
    check("claim.wait-queue-wakes-once: all waiters parked",
        parked.size() == waiters, "parked=" + parked.size());
    t.publish(value);
    boolean allWoken = parked.stream().allMatch(f -> f.blockedOn == null);
    check("claim.wait-queue-wakes-once: publish wakes every waiter", allWoken,
        "woken=" + parked.stream().filter(f -> f.blockedOn == null).count());
    boolean allShare = true;
    for (Fiber f : parked) {
      f.next = new EnterThunk(t).entry();
      int st = Dispatcher.run(f);
      allShare &= st == Abi.DONE && f.r[0] == value;
    }
    check("claim.wait-queue-wakes-once: every waiter shares one value", allShare,
        "r0 mismatch");
  }

  /**
   * Deterministic resumption across two capabilities: an owner on cap 0
   * publishes while a waiter parked from cap 1 resumes with the identical
   * value (cross-capability wake, no lost wakeup).
   */
  private static void capTwoCapDeterministicResumption() {
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    s.bindCarrier(1);
    try {
      Con value = con(17);
      Thunk t = new Thunk(new ConstBody(value).entry());
      if (!t.tryClaimForTest()) {
        check("cap.two-cap-deterministic-resumption: claim", false, "claim failed");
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
      check("cap.two-cap-deterministic-resumption: cap-1 waiter parks",
          stepped && waiter.blockedOn == t, "blockedOn=" + waiter.blockedOn);
      s.runUntilIdle();
      check("cap.two-cap-deterministic-resumption: owner publishes",
          t.stateAcquire() == Thunk.INDIRECTION
              && owner.state == FiberState.DONE && ownerRec.saw,
          "state=" + t.stateAcquire() + " owner=" + owner.state
              + " rec=" + ownerRec.got);
      check("cap.two-cap-deterministic-resumption: waiter shares value",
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

  // ------------------------------------------------------------ black-hole legs

  /**
   * LOW-1/BH-4: entering your own black hole raises {@code <<loop>>}
   * (nonTermination) to the owner instead of parking forever, and the
   * UPDATE unwind leaves the cell retryable.
   */
  private static void bhSelfCycleNonTermination() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con(19);
      ReenterBody body = new ReenterBody(value);
      Thunk t = new Thunk(body.entry());
      body.cell.set(t);
      RecordHandler handler = new RecordHandler("bh-loop-h");
      Fiber owner = s.newFiber(0);
      CatchFrame.push(owner, handler.self, Abi.UNMASKED);
      owner.next = new EnterThunk(t).entry();
      s.runUntilIdle();
      Object got = handler.got;
      boolean loop = got == RtsExceptions.nonTermination();
      check("bh.self-cycle-nontermination: owner raised <<loop>>",
          loop && handler.count == 1, "got=" + got + " count=" + handler.count);
      check("bh.self-cycle-nontermination: no stranded black hole",
          t.stateAcquire() != Thunk.BLACKHOLE && t.blackholeOwnerAcquire() == null,
          "state=" + t.stateAcquire());
      check("bh.self-cycle-nontermination: body ran once",
          body.runs.get() == 1, "runs=" + body.runs.get());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * After a self-cycle the same cell retries safely: the synchronous failure
   * is cached (W7-3), so the second force deterministically re-raises the
   * same {@code <<loop>>} to its caller without re-running the body
   * ({@code noDuplicate#}) and without stranding the cell.
   */
  private static void bhRetryAfterLoopClean() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = con(23);
      ReenterBody body = new ReenterBody(value);
      Thunk t = new Thunk(body.entry());
      body.cell.set(t);
      RecordHandler first = new RecordHandler("bh-retry-h1");
      Fiber o1 = s.newFiber(0);
      CatchFrame.push(o1, first.self, Abi.UNMASKED);
      o1.next = new EnterThunk(t).entry();
      s.runUntilIdle();
      check("bh.retry-after-loop-clean: first force loops", first.count == 1
          && first.got == RtsExceptions.nonTermination(), "got=" + first.got);
      RecordHandler second = new RecordHandler("bh-retry-h2");
      Fiber o2 = s.newFiber(0);
      CatchFrame.push(o2, second.self, Abi.UNMASKED);
      o2.next = new EnterThunk(t).entry();
      s.runUntilIdle();
      check("bh.retry-after-loop-clean: retry re-raises cached <<loop>>",
          second.count == 1 && second.got == RtsExceptions.nonTermination(),
          "got=" + second.got + " count=" + second.count);
      check("bh.retry-after-loop-clean: body evaluated once",
          body.runs.get() == 1, "runs=" + body.runs.get());
      check("bh.retry-after-loop-clean: cell never stranded",
          t.stateAcquire() != Thunk.BLACKHOLE && t.blackholeOwnerAcquire() == null,
          "state=" + t.stateAcquire());
    } finally {
      s.unbindCarrier(0);
    }
  }

  // ------------------------------------------------------------ async legs

  /**
   * An UNMASKED fiber parked on a black hole observes a pending
   * {@code throwTo} immediately at the next safe-point poll.
   */
  private static void asyncUnmaskedBhInterrupt() {
    AsyncHarness h = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = h;
    f.mask = Abi.UNMASKED;
    Thunk th = new Thunk(new ConstBody(con(29)).entry());
    if (!th.tryClaimForTest()) {
      check("async.unmasked-bh-interrupt: claim", false, "claim failed");
      return;
    }
    f.blockedOn = th;
    f.pushInfo(Stop.frame(0, 0));
    RecordHandler handler = new RecordHandler("bh-async-h");
    CatchFrame.push(f, handler.self, Abi.UNMASKED);
    h.throwTo(f, new HsException(HsException.USER, "bh-async"), "bh-async");
    f.next = new DoneBody().entry();
    int st = Dispatcher.run(f);
    check("async.unmasked-bh-interrupt: waiter sees throwTo",
        isUserPayload(handler.got, "bh-async") && handler.count == 1,
        "got=" + handler.got + " count=" + handler.count);
    check("async.unmasked-bh-interrupt: waiter not stranded",
        st == Abi.DONE && f.blockedOn == null,
        "st=" + st + " blockedOn=" + f.blockedOn);
    th.revertBlackhole();
    check("async.unmasked-bh-interrupt: queue drains after revert",
        th.stateAcquire() == Thunk.UNEVALUATED,
        "state=" + th.stateAcquire());
  }

  /**
   * A MASKED_INTERRUPTIBLE black-hole wait defers {@code throwTo}
   * (blocked, still parked, exactly one pending); unmasking delivers
   * exactly once at the next poll with no stranded queue.
   */
  private static void asyncMaskedDefersUnmaskDeliversOnce() {
    AsyncHarness h = new AsyncHarness();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.asyncHarness = h;
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Thunk th = new Thunk(new ConstBody(con(31)).entry());
    if (!th.tryClaimForTest()) {
      check("async.masked-defers-unmask-delivers-once: claim", false, "claim failed");
      return;
    }
    synchronized (RtsLock.LOCK) {
      f.blockedOn = th;
      f.state = FiberState.BLOCKED;
    }
    f.pushInfo(Stop.frame(0, 0));
    RecordHandler handler = new RecordHandler("bh-mi-h");
    CatchFrame.push(f, handler.self, Abi.MASKED_INTERRUPTIBLE);
    h.throwTo(f, new HsException(HsException.USER, "bh-mi"), "bh-mi");
    check("async.masked-defers-unmask-delivers-once: masked defers",
        handler.count == 0 && f.pendingAsyncCount() == 1
            && f.blockedOn == th && f.state == FiberState.BLOCKED,
        "count=" + handler.count + " pending=" + f.pendingAsyncCount());
    f.mask = Abi.UNMASKED;
    int st = h.tryDeliver(f, "cafstress-unmask");
    check("async.masked-defers-unmask-delivers-once: unmask polls RAISE",
        st == Abi.RAISE, "st=" + st);
    f.next = new DoneBody().entry();
    int dst = Dispatcher.run(f);
    check("async.masked-defers-unmask-delivers-once: delivered exactly once",
        isUserPayload(handler.got, "bh-mi") && handler.count == 1
            && dst == Abi.DONE && f.pendingAsyncCount() == 0,
        "got=" + handler.got + " count=" + handler.count + " st=" + dst);
    th.revertBlackhole();
    check("async.masked-defers-unmask-delivers-once: no stranded queue",
        th.stateAcquire() == Thunk.UNEVALUATED && f.blockedOn == null,
        "state=" + th.stateAcquire() + " blockedOn=" + f.blockedOn);
  }

  // ------------------------------------------------------------ negative legs

  /** {@link Thunk#link} outside a park staging section fails closed. */
  private static void negLinkWithoutStagingRefuses() {
    Scheduler s = new Scheduler(1);
    Thunk t = new Thunk(new ConstBody(con(37)).entry());
    if (!t.tryClaimForTest()) {
      check("neg.link-without-staging-refuses: claim", false, "claim failed");
      return;
    }
    Fiber f = newUnqueued(s, 0);
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.BLACK_HOLE,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, t, f, 0L);
    boolean refused = false;
    try {
      t.link(f, edge);
    } catch (IllegalStateException e) {
      refused = true;
    }
    check("neg.link-without-staging-refuses: link refused", refused, "no refusal");
    check("neg.link-without-staging-refuses: cell untouched",
        t.stateAcquire() == Thunk.BLACKHOLE, "state=" + t.stateAcquire());
  }

  /** Reverting a published cell is a no-op: the value survives. */
  private static void negRevertPublishedIsNoop() {
    Con value = con(41);
    Thunk t = new Thunk(new ConstBody(value).entry());
    if (!t.tryClaimForTest()) {
      check("neg.revert-published-is-noop: claim", false, "claim failed");
      return;
    }
    t.publish(value);
    t.revertBlackhole();
    check("neg.revert-published-is-noop: value survives revert",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire() + " payload=" + t.payload());
  }

  /** A second link stage on the same thread refuses; the first stage stands. */
  private static void negDoubleLinkStageRefuses() {
    boolean refused = false;
    try {
      CafRegistry.beginLinkStage();
      try {
        CafRegistry.beginLinkStage();
      } catch (IllegalStateException e) {
        refused = true;
      } finally {
        CafRegistry.abortLinkStage();
      }
    } finally {
      CafRegistry.abortLinkStageIfActive();
    }
    check("neg.double-link-stage-refuses: nested stage refused", refused,
        "no refusal");
  }

  /** Commit/abort with no active stage refuse instead of touching cells. */
  private static void negCommitWithoutStageRefuses() {
    CafRegistry.abortLinkStageIfActive();
    boolean commitRefused = false;
    try {
      CafRegistry.commitLinkStage();
    } catch (IllegalStateException e) {
      commitRefused = true;
    }
    boolean abortRefused = false;
    try {
      CafRegistry.abortLinkStage();
    } catch (IllegalStateException e) {
      abortRefused = true;
    }
    check("neg.commit-without-stage-refuses: commit refused", commitRefused,
        "no refusal");
    check("neg.commit-without-stage-refuses: abort refused", abortRefused,
        "no refusal");
  }

  /** Null CAF keys and cells fail closed at registration. */
  private static void negNullCafRegistrationRefuses() {
    int refusals = 0;
    try {
      CafRegistry.register(null, Thunk.cafThunk(new ConstBody(con(43)).entry()));
    } catch (RuntimeException e) {
      refusals++;
    }
    try {
      CafRegistry.register("cafstress:null-cell", null);
    } catch (RuntimeException e) {
      refusals++;
    }
    try {
      CafRegistry.RUNTIME.putIfAbsent(null, Thunk.cafThunk(new ConstBody(con(44)).entry()));
    } catch (RuntimeException e) {
      refusals++;
    }
    check("neg.null-caf-registration-refuses: all null inputs refused",
        refusals == 3, "refusals=" + refusals);
  }

  /**
   * A link-stage commit racing a different committed object for the same key
   * refuses instead of silently aliasing: while this thread stages {@code
   * first}, a peer thread publishes {@code second} for the same key, so the
   * staged commit conflicts and the peer's resident stands.
   */
  private static void negDoubleCafCommitConflicts() throws Exception {
    CafRegistry.resetForTests();
    try {
      String key = "cafstress:conflict:" + System.nanoTime();
      Thunk first = Thunk.cafThunk(new ConstBody(con(47)).entry());
      Thunk second = Thunk.cafThunk(new ConstBody(con(53)).entry());
      CafRegistry.beginLinkStage();
      try {
        CafRegistry.RUNTIME.putIfAbsent(key, first);
        AtomicReference<Object> peerSaw = new AtomicReference<>();
        Thread peer = new Thread(() -> peerSaw.set(CafRegistry.register(key, second)));
        peer.start();
        peer.join(30000L);
        check("neg.double-caf-commit-conflicts: peer published",
            !peer.isAlive() && peerSaw.get() == second,
            "peer saw=" + peerSaw.get());
        boolean conflicted = false;
        try {
          CafRegistry.commitLinkStage();
        } catch (IllegalStateException e) {
          conflicted = true;
        }
        check("neg.double-caf-commit-conflicts: conflicting commit refused",
            conflicted, "no refusal");
        check("neg.double-caf-commit-conflicts: peer resident kept",
            CafRegistry.lookup(key) == second, "lookup=" + CafRegistry.lookup(key));
      } finally {
        CafRegistry.abortLinkStageIfActive();
      }
    } finally {
      CafRegistry.resetForTests();
    }
  }

  /**
   * Double registration without a stage keeps the first resident cell and
   * reports it (registration before publication, never overwrite).
   */
  private static void negDoubleRegisterKeepsResident() {
    CafRegistry.resetForTests();
    try {
      String key = "cafstress:double:" + System.nanoTime();
      Thunk first = Thunk.cafThunk(new ConstBody(con(59)).entry());
      Thunk second = Thunk.cafThunk(new ConstBody(con(61)).entry());
      Object r1 = CafRegistry.register(key, first);
      Object r2 = CafRegistry.register(key, second);
      check("neg.double-register-keeps-resident: first wins",
          r1 == first && r2 == first && CafRegistry.lookup(key) == first,
          "r1=" + r1 + " r2=" + r2);
    } finally {
      CafRegistry.resetForTests();
    }
  }
}
