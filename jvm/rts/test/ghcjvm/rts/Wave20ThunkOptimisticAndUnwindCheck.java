// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 20-3 check (TODO lines 106, 110): lock-free single-carrier
 * {@link Thunk#publish}, {@code CatchFrame} {@code allowUserFfi} snapshot
 * caching, precomputed {@link Info#isUnwindSpecial}, pooled short-lived
 * {@link Fiber} stacks, and the fast single-shot RTS timer path.
 *
 * <ul>
 *   <li>Lock-free publish: an uncontended publish completes while another
 *   thread holds {@link RtsLock#LOCK} (impossible for the old monitor
 *   path); a 200-round two-thread claim/publish race never loses a wakeup
 *   and always shares the single value; publishing an evaluated thunk
 *   publishes its payload (the slot never points at a {@code Thunk}),
 *   while a single-entry {@link ApStack} suspension keeps its indirection.
 *   </li>
 *   <li>Unwind agreement: {@link Info#isUnwindSpecial} matches {@link
 *   Fiber#isUnwindSpecial} on every known special frame (plus negatives),
 *   so the one-field {@code pushInfo} check cannot drift from the audit
 *   source of truth.</li>
 *   <li>Pool reuse: a released default-sized bank pair is handed back out
 *   (array identity), scrubbed (no stale references — Weak-clean), bounded
 *   (8 pairs), with grown banks declined; the production
 *   {@code forkConfigured} path participates.</li>
 *   <li>Timeout: an already-due timer settles at arm time (same BLOCK,
 *   same edge settlement, same trace, wake outside the lock) and a later
 *   cancel observes the standard post-fire outcome; positive delays are
 *   unchanged.</li>
 *   <li>Catch flag: the per-unwind snapshot tracks live
 *   {@code System.setProperty} toggles and installs the handler identically
 *   in both modes, differing only in the documented mask-restore push.</li>
 * </ul>
 */
public final class Wave20ThunkOptimisticAndUnwindCheck {
  private Wave20ThunkOptimisticAndUnwindCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    lockFreePublishWithoutLock();
    publishWakesContendedWaiter();
    publishRaceNoLostWakeup();
    publishUnwrapsEvaluatedThunk();
    unwindSpecialAgreement();
    stackPoolReuse();
    timeoutAlreadyDueFastPath();
    timeoutPositiveDelayUnchanged();
    catchFlagSnapshot();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave20-thunk-optimistic-unwind-cases ok");
  }

  // ------------------------------------------------------------ fixtures

  private static Con conVal(long v) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {v}, new Object[0]);
  }

  private static final class ConstBody extends Code {
    private final Con value;
    private final Info self;

    ConstBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "w20-const-thunk");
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

  /** Default-unwind frame shape (ordinary generated return point, negative control). */
  private static final class PlainReturn extends Code {
    private static final PlainReturn CODE = new PlainReturn();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "w20-plain", 0, 0, 0, 0);

    static Info frame() {
      return FRAME;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w20-plain ran");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w20-enter-thunk", 0, 0, 0, 0);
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

  private static Fiber standalone() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  // ------------------------------------------------- lock-free publish

  /**
   * The fast path takes no lock: a publish of an uncontended (bare-owner)
   * thunk completes while another thread holds {@link RtsLock#LOCK}. The
   * old monitor path would block until the join timed out.
   */
  private static void lockFreePublishWithoutLock() throws Exception {
    Con value = conVal(1);
    Thunk t = new Thunk(new ConstBody(value).entry());
    Fiber owner = standalone();
    owner.r[0] = t;
    int st = t.enter(owner);
    check("w20: claim installs bare owner",
        st == Abi.CONTINUE && t.blackholeOwner() == owner,
        "st=" + st + " owner=" + t.blackholeOwner());
    Thread pub = new Thread(() -> t.publish(value));
    pub.setDaemon(true);
    synchronized (RtsLock.LOCK) {
      pub.start();
      pub.join(15000);
      check("w20: lock-free publish completes while RtsLock held", !pub.isAlive(),
          "publish blocked: slow path took the lock");
    }
    pub.join(15000);
    check("w20: publisher drained", !pub.isAlive(), "publisher still alive");
    check("w20: value published without lock",
        t.stateAcquire() == Thunk.INDIRECTION && t.payload() == value,
        "state=" + t.stateAcquire() + " payload=" + t.payload());
  }

  /** Contended publish still drains and wakes through the locked slow path. */
  private static void publishWakesContendedWaiter() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con value = conVal(7);
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber waiter = s.newFiber(0);
      Fiber owner = s.newFiber(0);
      owner.r[0] = t;
      int st = t.enter(owner);
      check("w20: contended claim installs bare owner", st == Abi.CONTINUE,
          "st=" + st);
      waiter.next = new EnterThunk(t).entry();
      boolean stepped = s.stepCapability(0);
      check("w20: waiter parks on black hole", stepped && waiter.blockedOn == t,
          "stepped=" + stepped + " blockedOn=" + waiter.blockedOn);
      t.publish(value);
      check("w20: contended publish stores the shared value", t.payload() == value,
          "payload=" + t.payload());
      // Scheduler-attached waiters clear blockedOn when the owner applies
      // the posted wake (never inside postWake itself): drain, then the pin
      // must lift.
      s.caps.get(0).drainInbox();
      check("w20: applied wake lifts the park pin", waiter.blockedOn == null,
          "blockedOn=" + waiter.blockedOn);
      s.runUntilIdle();
      check("w20: waiter completes with shared value",
          waiter.state == FiberState.DONE && waiter.r[0] == value,
          "state=" + waiter.state + " r0=" + waiter.r[0]);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Two-thread claim/publish race, 200 rounds: the contender installs the
   * black hole while the owner publishes (in either order). Whoever wins
   * the slot CAS, the contender always ends up sharing the single value —
   * never stuck parked, never torn, never a second evaluation.
   */
  private static void publishRaceNoLostWakeup() throws Exception {
    int rounds = 200;
    int bad = 0;
    String detail = "";
    for (int i = 0; i < rounds; i++) {
      Con value = conVal(1000 + i);
      Thunk t = new Thunk(new ConstBody(value).entry());
      Fiber owner = standalone();
      owner.r[0] = t;
      t.enter(owner);
      CountDownLatch gate = new CountDownLatch(1);
      AtomicReference<String> outcome = new AtomicReference<>("none");
      Thread contender = new Thread(() -> {
        try {
          if (!gate.await(15, TimeUnit.SECONDS)) {
            outcome.set("gate-timeout");
            return;
          }
          Fiber c = standalone();
          c.r[0] = t;
          int st = t.enter(c);
          if (st == Abi.BLOCK) {
            long end = System.nanoTime() + 15_000_000_000L;
            while (c.blockedOn == t && System.nanoTime() < end) {
              Thread.onSpinWait();
            }
            if (c.blockedOn == t) {
              outcome.set("stuck-parked");
              return;
            }
            c.r[0] = t;
            st = t.enter(c);
          }
          if (st == Abi.RETURN && c.r[0] == value) {
            outcome.set("shared");
          } else {
            outcome.set("st=" + st + " r0=" + c.r[0]);
          }
        } catch (Exception e) {
          outcome.set("ex=" + e);
        }
      });
      contender.setDaemon(true);
      Thread publisher = new Thread(() -> {
        try {
          if (gate.await(15, TimeUnit.SECONDS)) {
            t.publish(value);
          }
        } catch (Exception e) {
          outcome.set("pub-ex=" + e);
        }
      });
      publisher.setDaemon(true);
      contender.start();
      publisher.start();
      gate.countDown();
      contender.join(25000);
      publisher.join(25000);
      boolean settled = "shared".equals(outcome.get())
          && !contender.isAlive()
          && !publisher.isAlive()
          && t.stateAcquire() == Thunk.INDIRECTION
          && t.payload() == value;
      if (!settled) {
        bad++;
        detail = "round " + i + ": " + outcome.get();
      }
    }
    check("w20: contended publish race shares one value, no lost wakeup (" + rounds + ")",
        bad == 0, bad + " bad: " + detail);
  }

  /**
   * Publishing an evaluated thunk publishes its payload (the slot never
   * points at a {@code Thunk}); a single-entry {@link ApStack} suspension
   * keeps its indirection so a concurrent resume cannot run it twice.
   */
  private static void publishUnwrapsEvaluatedThunk() {
    Con value = conVal(3);
    Thunk inner = new Thunk(new ConstBody(value).entry());
    Fiber o1 = standalone();
    o1.r[0] = inner;
    inner.enter(o1);
    inner.publish(value);
    check("w20: inner thunk evaluated", inner.stateAcquire() == Thunk.INDIRECTION,
        "state=" + inner.stateAcquire());
    Thunk outer = new Thunk(new ConstBody(value).entry());
    Fiber o2 = standalone();
    o2.r[0] = outer;
    outer.enter(o2);
    outer.publish(inner);
    check("w20: evaluated thunk unwrapped to payload",
        outer.stateAcquire() == Thunk.INDIRECTION && outer.payload() == value,
        "payload=" + outer.payload());
    ApStack ap = new ApStack(List.of());
    Thunk susp = new Thunk(new ConstBody(value).entry());
    susp.publishApStack(ap);
    Thunk outer2 = new Thunk(new ConstBody(value).entry());
    Fiber o3 = standalone();
    o3.r[0] = outer2;
    outer2.enter(o3);
    outer2.publish(susp);
    check("w20: suspension indirection kept, not duplicated",
        outer2.stateAcquire() == Thunk.INDIRECTION && outer2.payload() == susp,
        "payload=" + outer2.payload());
  }

  // ------------------------------------------------- unwind agreement

  private static void agree(String name, Info i) {
    boolean viaMethod = Fiber.isUnwindSpecial(i);
    check("w20: unwind-special agreement " + name, viaMethod == i.isUnwindSpecial,
        "method=" + viaMethod + " field=" + i.isUnwindSpecial);
  }

  private static void unwindSpecialAgreement() {
    agree("update", ThunkUpdate.frame());
    agree("catch", CatchFrame.frame());
    agree("catch-compiled", CatchFrame.compiledFrame());
    agree("mask", MaskFrame.frame());
    agree("atomically", AtomicallyFrame.frame());
    agree("atomically-restart", AtomicallyRestartFrame.frame());
    agree("catch-retry", CatchRetryFrame.frame());
    agree("catch-stm", CatchStmFrame.frame());
    agree("underflow", UnderflowFrame.frame());
    agree("r0seed", StmCatchOps.R0Seed.frame());
    agree("enter-updatee", Thunk.EnterUpdatee.frame());
    agree("async-resume", AsyncResume.frame());
    agree("stop-00", Stop.frame(0, 0));
    agree("stop-12", Stop.frame(1, 2));
    agree("annotate", AnnotateStackFrame.frame());
    agree("annotate-geom", AnnotateStackFrame.frameFor(1, 1));
    agree("plain-return", PlainReturn.frame());
    check("w20: unwind-special default case negative",
        !Fiber.isUnwindSpecial(PlainReturn.frame()) && !PlainReturn.frame().isUnwindSpecial,
        "plain return reports special");
    check("w20: unwind-special null negative", !Fiber.isUnwindSpecial(null), "null special");
    check("w20: unwind-special field actually fires",
        ThunkUpdate.frame().isUnwindSpecial && CatchFrame.frame().isUnwindSpecial
            && !PlainReturn.frame().isUnwindSpecial,
        "field stuck");
  }

  // ------------------------------------------------- stack pool

  private static long[] fiberWs(Fiber f) throws Exception {
    Field fld = Fiber.class.getDeclaredField("ws");
    fld.setAccessible(true);
    return (long[]) fld.get(f);
  }

  private static Object[] fiberRs(Fiber f) throws Exception {
    Field fld = Fiber.class.getDeclaredField("rs");
    fld.setAccessible(true);
    return (Object[]) fld.get(f);
  }

  private static int fiberRsp(Fiber f) throws Exception {
    Field fld = Fiber.class.getDeclaredField("rsp");
    fld.setAccessible(true);
    return fld.getInt(f);
  }

  /**
   * Released default-sized banks come back out (array identity), scrubbed
   * (every ref slot null — no stale Haskell reference survives into the
   * pool, Weak-clean), bounded (8 pairs), with grown banks declined.
   */
  private static void stackPoolReuse() throws Exception {
    Scheduler s = new Scheduler(1);
    StackBankPool pool = s.caps.get(0).bankPool;
    Fiber parent = s.newFiber(0);
    parent.mask = Abi.UNMASKED;
    long misses0 = pool.acquireMisses();
    // The production fork path allocates through the pool (miss on empty).
    Fiber c1 = s.forkConfigured(parent, Stop.frame(0, 1), new Object(), 0, false);
    check("w20: forkConfigured spawns pooled fiber",
        c1 != null && c1.scheduler == s && c1.capId == 0
            && pool.acquireMisses() == misses0 + 1 && pool.pooledPairs() == 0,
        "forked=" + c1 + " misses=" + pool.acquireMisses());
    long[] w1 = fiberWs(c1);
    c1.pushR(new Object());
    c1.pushR("w20-dirty");
    check("w20: pooled fiber banks are default-sized",
        w1.length == Fiber.INITIAL_BANK_SLOTS
            && fiberRs(c1).length == Fiber.INITIAL_BANK_SLOTS,
        "ws=" + w1.length);
    c1.releaseDoneStorage();
    check("w20: release returns banks to the pool", pool.pooledPairs() == 1,
        "pairs=" + pool.pooledPairs());
    // Scrub proof on the raw pair: every slot null (the release filled the
    // whole bank, including slots live at release).
    StackBankPool.BankPair raw = pool.acquire();
    boolean clean = raw != null && raw.ws() == w1;
    if (clean) {
      for (Object o : raw.rs()) {
        if (o != null) {
          clean = false;
          break;
        }
      }
    }
    check("w20: released ref bank scrubbed clean (no stale refs)", clean, "dirty slot");
    if (raw != null) {
      pool.release(raw.ws(), raw.rs());
    }
    // The scrub-proof acquire above counts as a hit too: re-baseline.
    long hits1 = pool.acquireHits();
    Fiber c2 = s.forkConfigured(parent, Stop.frame(0, 1), new Object(), 0, false);
    check("w20: pool hit reuses banks (identity)",
        pool.acquireHits() == hits1 + 1
            && fiberWs(c2) == w1,
        "hits=" + pool.acquireHits());
    // The spawn itself pushes the Stop frame into the reused bank (live
    // extent [0, rsp)); everything above it must still be null.
    Object[] r2 = fiberRs(c2);
    boolean tailClean = true;
    for (int i = fiberRsp(c2); i < r2.length; i++) {
      if (r2[i] != null) {
        tailClean = false;
        break;
      }
    }
    check("w20: reused bank tail clean above live extent", tailClean, "dirty slot");
    for (int i = 0; i < 20; i++) {
      pool.release(new long[Fiber.INITIAL_BANK_SLOTS], new Object[Fiber.INITIAL_BANK_SLOTS]);
    }
    check("w20: pool bounded at 8 pairs", pool.pooledPairs() == StackBankPool.MAX_PAIRS,
        "pairs=" + pool.pooledPairs());
    check("w20: grown banks declined",
        !pool.release(new long[128], new Object[128])
            && !pool.release(null, new Object[Fiber.INITIAL_BANK_SLOTS]),
        "accepted wrong shape");
    // Drain: every retained pair must be scrubbed (Weak retention probe —
    // the pool itself stays reachable from the capability by design, but it
    // must never carry a live Haskell reference).
    StackBankPool.BankPair p;
    boolean retainedClean = true;
    while ((p = pool.acquire()) != null) {
      for (Object o : p.rs()) {
        if (o != null) {
          retainedClean = false;
        }
      }
    }
    check("w20: no retained references in pool (Weak-clean)", retainedClean, "dirty pair");
  }

  // ------------------------------------------------- timeout fast path

  private static void step(Scheduler s, int cap, int n) {
    for (int i = 0; i < n; i++) {
      s.stepCapability(cap);
    }
  }

  /** An already-due timer settles at arm time with identical observables. */
  private static void timeoutAlreadyDueFastPath() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 0L);
      check("w20: zero delay BLOCKs parked", st == Abi.BLOCK
          && f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "st=" + st + " state=" + f.state);
      check("w20: already-due timer fires without advance",
          s.trace.contains("timer-arm") && s.trace.contains("timer-fire"),
          s.trace.toString());
      Object blocked = f.blockedOn;
      check("w20: zero-delay parks on a timer handle",
          blocked instanceof TimerService.Handle, String.valueOf(blocked));
      TimerService.Handle h = (TimerService.Handle) blocked;
      check("w20: cancel after instant fire is false (post-fire)", !ts.cancel(h),
          "cancelled an already-fired timer");
      s.caps.get(0).drainInbox();
      step(s, 0, 10);
      check("w20: zero-delay resumes to DONE",
          f.state == FiberState.DONE && f.blockedOn == null && f.waitToken == null,
          "state=" + f.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /** Positive delays keep the queued behavior (no fire before deadline). */
  private static void timeoutPositiveDelayUnchanged() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 1500L);
      check("w20: positive delay BLOCKs", st == Abi.BLOCK, "st=" + st);
      check("w20: no fire at arm", !s.trace.contains("timer-fire"), s.trace.toString());
      ts.advanceVirtual(1);
      check("w20: no fire before deadline", !s.trace.contains("timer-fire"),
          s.trace.toString());
      // Head-cancel fast path: uncontended single timer cancels true.
      Object blocked = f.blockedOn;
      check("w20: positive delay parks on a timer handle",
          blocked instanceof TimerService.Handle, String.valueOf(blocked));
      check("w20: head cancel succeeds",
          ts.cancel((TimerService.Handle) blocked), "cancel false");
      check("w20: cancelled timer recorded", s.trace.contains("timer-cancel"),
          s.trace.toString());
      ts.advanceVirtual(1);
      check("w20: cancelled timer never fires", !s.trace.contains("timer-fire"),
          s.trace.toString());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  // ------------------------------------------------- catch flag snapshot

  /**
   * The per-unwind snapshot tracks live property toggles and installs the
   * handler identically in both modes; only the documented mask-restore
   * push differs.
   */
  private static void catchFlagSnapshot() {
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    try {
      for (boolean flag : new boolean[] {false, true}) {
        if (flag) {
          System.setProperty("ghcjvm.allowUserFfi", "true");
        } else {
          System.setProperty("ghcjvm.allowUserFfi", "false");
        }
        check("w20: snapshot tracks toggle " + flag,
            Scheduler.isAllowUserFfi() == flag, "snapshot stuck");
        Fiber f = standalone();
        f.pushInfo(Stop.frame(0, 1));
        Info handler = Stop.frame(0, 1);
        if (!CatchFrame.push(f, handler, Abi.MASKED_UNINTERRUPTIBLE)) {
          check("w20: catch push flag=" + flag, false, f.faultMessage());
          continue;
        }
        f.mask = Abi.MASKED_UNINTERRUPTIBLE;
        Object payload = new Object();
        f.raised = new HsException(HsException.USER, payload);
        int st = CatchFrame.frame().code.unwind(f);
        check("w20: unwind installs handler flag=" + flag,
            st == Abi.CONTINUE && f.next == handler && f.r[0] == payload
                && f.raised == null && f.mask == Abi.MASKED_UNINTERRUPTIBLE,
            "st=" + st + " next=" + f.next);
        check("w20: mask-restore push flag=" + flag,
            (f.topInfo() == MaskFrame.frame()) != flag,
            "top=" + f.topInfo());
      }
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }
}
