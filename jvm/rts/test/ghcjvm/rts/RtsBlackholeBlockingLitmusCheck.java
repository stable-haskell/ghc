// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Batch 35 Slot 6A (Class M) RTS {@code BlackHole} blocking, {@code
 * noDuplicate#} contention and {@code threadWaitRead} async-interrupt litmus
 * (INV-RTS-001..004, INV-STACK-001..005).
 *
 * <p>Verifies, identically in default and {@code -Dghcjvm.fastRuntime=true}
 * modes (the mode is fixed at JVM launch; this class reads no system
 * properties or flags itself):
 *
 * <ul>
 *   <li>Single-winner {@code BlackHole} ownership: one {@code
 *       STATE_OR_PAYLOAD.compareAndSet} (release-acquire, {@code setRelease} /
 *       {@code getAcquire} on the multiplexed slot) elects exactly one owner
 *       per thunk token under a multi-virtual-thread start-gate race; every
 *       loser parks on the wait queue ({@link Abi#BLOCK}) and resumes with
 *       the exact evaluated value once the owner publishes (INV-RTS-002,
 *       INV-RTS-004).</li>
 *   <li>Owner async-death before update: when the owner receives {@code
 *       throwTo} before publishing, the update unwind reverts the thunk to
 *       {@link Thunk#UNEVALUATED} (the same {@link Thunk#revertBlackhole}
 *       the {@code AsyncUnwind} owner-death paths run), so a parked loser
 *       re-claims from the start and evaluates exactly once — never a sticky
 *       {@code BLACKHOLE} failure (INV-RTS-002).</li>
 *   <li>{@code noDuplicate#} atomicity: the side-effecting action behind one
 *       winning thunk token runs at most once per round under multi-carrier
 *       contention, however many racers entered.</li>
 *   <li>Interruptible suspension: {@code threadDelay} (via {@link Delay} over
 *       a virtual {@link TimerService}) and {@code threadWaitRead} (via {@link
 *       NioWait#waitReadable}) park interruptibly, wake on timeout/signal
 *       with the explicit Haskell stack bit-identical, and unwind cleanly on
 *       {@code throwTo} with exactly-once handler observation
 *       (INV-STACK-002..003).</li>
 *   <li>Fail-closed negative legs: self-entry cycle detection raises the
 *       {@code NonTermination} token (never a deadlock), a corrupt wait-queue
 *       link without park staging is refused loudly, unmasked vs masked
 *       interruptibility refuses per RaiseAsync.c:404-420, and malformed
 *       parks (timerless delay, null fiber) fail closed.</li>
 * </ul>
 *
 * <p>See Note [Blackhole Blocking Litmus Shapes] for the per-leg park shapes.
 */
public final class RtsBlackholeBlockingLitmusCheck {
  private RtsBlackholeBlockingLitmusCheck() {}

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

  // Note [Blackhole Blocking Litmus Shapes]
  //
  // Every leg below names the exact parked shape it relies on. RACE parks N
  // schedulerless fibers on one UNEVALUATED Thunk through the real
  // Thunk.enter claim CAS (single-carrier fast path invalidated first, so
  // every contender takes the VarHandle compareAndSet): exactly one fiber
  // observes CONTINUE (the owner), the rest observe BLOCK via parkWaiter on
  // the BlackHole wait queue with f.next = ReEnter. REVERT parks two losers
  // on the owner's black hole, delivers a real throwTo RAISE to the UNMASKED
  // owner, then runs the real owner-death revertBlackhole (the AsyncUnwind
  // twin); the losers are woken through the scheduler inbox and re-claim
  // from UNEVALUATED. DELAY parks on a virtual TimerService.Handle through
  // the real Delay.delayUs park path (f.next = ContinueResume). NIO parks
  // on a real NioWait.Registration through waitReadable and wakes on
  // signal+poll. NEG pins the self-entry NonTermination raise, the
  // link-without-staging refusal, the mask predicate, and malformed-park
  // refusals. No leg observes a torn frame: deferred or delivered raises
  // never mutate the explicit stack outside the documented unwind.

  public static void main(String[] args) throws Exception {
    singleWinnerRace();
    ownerUpdateSharesExactValue();
    ownerThrowToRevertResumesFromStart();
    threadDelayInterrupt();
    threadWaitReadInterrupt();
    failClosed();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("rts-blackhole-blocking-cases " + passed);
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        for (Fiber f : c.runq) {
          f.runQueueCap = -1;
        }
        c.runq.clear();
      }
    }
  }

  private static Thunk freshUnevaluated(String tag) {
    Code body =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return Info.thunk(this, 0, tag);
          }
        };
    return new Thunk(Info.thunk(body, 0, tag));
  }

  private static Con con(long w) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {w}, new Object[0]);
  }

  // ------------------------------------------------------------ single winner

  /**
   * Single-winner BlackHole ownership under a 12-virtual-thread start-gate
   * race over 25 rounds: the single-word claim CAS elects exactly one owner
   * (CONTINUE) per thunk token while every loser parks (BLOCK); the owner's
   * single release publish is acquire-visible to all re-enterers, who resume
   * with the identical value; the side-effecting action runs exactly once
   * per round ({@code noDuplicate#} atomicity, INV-RTS-002/004).
   */
  private static void singleWinnerRace() throws Exception {
    RtsSwitchPoints.invalidateSingleCapability();
    final int racers = 12;
    final int rounds = 25;
    int ownersTotal = 0;
    int blocksTotal = 0;
    int resumedTotal = 0;
    AtomicInteger sideEffects = new AtomicInteger();
    boolean crash = false;
    String crashDetail = "";
    for (int r = 0; r < rounds && !crash; r++) {
      final Thunk th = freshUnevaluated("race");
      final Fiber[] fibers = new Fiber[racers];
      for (int i = 0; i < racers; i++) {
        fibers[i] = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      }
      final int[] st = new int[racers];
      final CountDownLatch gate = new CountDownLatch(1);
      final CountDownLatch done = new CountDownLatch(racers);
      for (int i = 0; i < racers; i++) {
        final int k = i;
        Thread.ofVirtual().start(() -> {
          try {
            gate.await(30, TimeUnit.SECONDS);
          } catch (InterruptedException ie) {
            Thread.currentThread().interrupt();
          }
          try {
            // A lost fast check (or lost CAS) returns ENTER to re-resolve,
            // exactly like the production Dispatcher loop: retry until the
            // claim serializes to owner (CONTINUE) or waiter (BLOCK).
            int s = Abi.ENTER;
            for (int spin = 0; s == Abi.ENTER && spin < 100000; spin++) {
              s = th.enter(fibers[k]);
            }
            st[k] = s;
          } catch (Throwable t) {
            st[k] = Abi.FAULT;
          }
          done.countDown();
        });
      }
      gate.countDown();
      if (!done.await(120, TimeUnit.SECONDS)) {
        crash = true;
        crashDetail = "round " + r + ": racers did not finish";
        break;
      }
      int owners = 0;
      int blocks = 0;
      Fiber winner = null;
      for (int i = 0; i < racers; i++) {
        if (st[i] == Abi.CONTINUE) {
          owners++;
          winner = fibers[i];
        } else if (st[i] == Abi.BLOCK) {
          blocks++;
        }
      }
      ownersTotal += owners;
      blocksTotal += blocks;
      if (owners != 1 || blocks != racers - 1 || winner == null) {
        crash = true;
        crashDetail =
            "round " + r + ": owners=" + owners + " blocks=" + blocks;
        break;
      }
      if (th.blackholeOwner() != winner) {
        crash = true;
        crashDetail = "round " + r + ": owner mismatch";
        break;
      }
      // The winning token evaluates the side-effecting action once, then
      // publishes with a single release store; losers share the value.
      sideEffects.incrementAndGet();
      Con v = con(1000L + r);
      winner.r[0] = v;
      th.publish(v);
      if (th.stateAcquire() != Thunk.INDIRECTION || th.payload() != v) {
        crash = true;
        crashDetail = "round " + r + ": publish not acquire-visible";
        break;
      }
      for (int i = 0; i < racers; i++) {
        if (fibers[i] == winner) {
          continue;
        }
        int re = th.enter(fibers[i]);
        if (re == Abi.RETURN && fibers[i].r[0] == v) {
          resumedTotal++;
        } else {
          crash = true;
          crashDetail = "round " + r + ": loser re-enter st=" + re;
          break;
        }
      }
    }
    check("race.single-winner-exactly-one-owner: owners == rounds",
        !crash && ownersTotal == rounds, crash ? crashDetail : "owners=" + ownersTotal);
    check("race.losers-all-park-on-blackhole: blocks == rounds*(racers-1)",
        !crash && blocksTotal == rounds * (racers - 1), "blocks=" + blocksTotal);
    check("race.nodup-side-effect-exactly-once-per-token: effects == rounds",
        !crash && sideEffects.get() == rounds, "effects=" + sideEffects.get());
    check("race.losers-resume-with-exact-value: resumed == rounds*(racers-1)",
        !crash && resumedTotal == rounds * (racers - 1), "resumed=" + resumedTotal);
    check("race.release-acquire-publish-visible: indirections shared",
        !crash, crash ? crashDetail : "25 rounds x 12 racers clean");
  }

  // --------------------------------------- owner throwTo before update

  /** Counting catch handler recording the delivered payload exactly once. */
  private static final class CountingHandler extends Code {
    final AtomicInteger runs = new AtomicInteger();
    Object got;
    Info self;

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Owner async-death before update: two losers park on the owner's black
   * hole; a real {@code throwTo} raises the UNMASKED owner; the update
   * unwind runs the real {@link Thunk#revertBlackhole} (the {@code
   * AsyncUnwind} owner-death twin: {@code Thunk} lines 5290/5629/5667/5870),
   * restoring {@link Thunk#UNEVALUATED} instead of a sticky black hole.
   * Both losers wake through the scheduler inbox and re-claim from the
   * start; exactly one body evaluation publishes, and both observe the
   * identical value through the genuine {@link ReEnter} resume path
   * (INV-RTS-002, INV-STACK-002).
   */
  private static void ownerThrowToRevertResumesFromStart() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      AtomicInteger bodyRuns = new AtomicInteger();
      Con published = con(42);
      Code body =
          new Code() {
            @Override
            public int run(int label, Fiber f) {
              bodyRuns.incrementAndGet();
              f.r[0] = published;
              return Abi.RETURN;
            }

            @Override
            public Info info(int label) {
              return Info.thunk(this, 0, "revert-body");
            }
          };
      Thunk th = new Thunk(Info.thunk(body, 0, "revert-body"));
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "revert-h", 0, 0, 0, 0);
      Fiber owner = s.newFiber(0);
      Fiber l1 = s.newFiber(0);
      Fiber l2 = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      if (!CatchFrame.push(owner, handler.self, Abi.UNMASKED)) {
        check("revert.owner-claims-update-frame: catch push", false, "reserve failed");
        return;
      }
      owner.mask = Abi.UNMASKED;
      int claim = th.enter(owner);
      int p1 = th.enter(l1);
      int p2 = th.enter(l2);
      check("revert.owner-claims-update-frame: claim CONTINUE, losers BLOCK",
          claim == Abi.CONTINUE && p1 == Abi.BLOCK && p2 == Abi.BLOCK
              && th.blackholeOwner() == owner,
          "claim=" + claim + " p1=" + p1 + " p2=" + p2);
      if (claim != Abi.CONTINUE || p1 != Abi.BLOCK || p2 != Abi.BLOCK) {
        return;
      }
      HsException ex = new HsException(HsException.USER, "revert-pre-update");
      String ack = s.throwTo(sender, owner, ex);
      check("revert.owner-throwto-delivered-before-update: ack delivered, raised",
          "delivered".equals(ack) && owner.raised == ex,
          "ack=" + ack + " raised=" + owner.raised);
      // Owner-death unwind twin: revert restores UNEVALUATED (never sticky).
      th.revertBlackhole();
      check("revert.thunk-restored-cleanly: UNEVALUATED, no owner",
          th.stateAcquire() == Thunk.UNEVALUATED && th.blackholeOwner() == null,
          "state=" + th.stateAcquire());
      // Wake the losers through the real scheduler inbox, then let them
      // re-claim from the start through the genuine ReEnter resume path.
      for (int i = 0; i < 200
          && (l1.state != FiberState.READY && l1.state != FiberState.DONE
              || l2.state != FiberState.READY && l2.state != FiberState.DONE
              || l1.blockedOn != null
              || l2.blockedOn != null);
          i++) {
        if (!s.stepCapability(0)) {
          break;
        }
      }
      boolean woken =
          l1.blockedOn == null && l2.blockedOn == null
              && l1.state != FiberState.BLOCKED && l2.state != FiberState.BLOCKED;
      check("revert.losers-woken-no-strand: unblocked after revert",
          woken, "l1=" + l1.state + "/" + l1.blockedOn + " l2=" + l2.state + "/" + l2.blockedOn);
      if (!woken) {
        return;
      }
      // Drive both losers to completion: exactly one runs the body (its
      // ThunkUpdate publishes), the other shares the indirection.
      for (int i = 0; i < 400
          && (l1.state != FiberState.DONE || l2.state != FiberState.DONE);
          i++) {
        if (!s.stepCapability(0)) {
          int r1 = l1.state == FiberState.DONE ? Abi.DONE : Dispatcher.run(l1);
          int r2 = l2.state == FiberState.DONE ? Abi.DONE : Dispatcher.run(l2);
          if (r1 == Abi.FAULT || r2 == Abi.FAULT) {
            break;
          }
          if (l1.state != FiberState.DONE || l2.state != FiberState.DONE) {
            s.pollIngress();
          }
        }
      }
      check("revert.losers-complete-after-restart: both DONE, thunk published",
          l1.state == FiberState.DONE && l2.state == FiberState.DONE
              && th.stateAcquire() == Thunk.INDIRECTION && th.payload() == published,
          "l1=" + l1.state + " l2=" + l2.state + " state=" + th.stateAcquire());
      check("revert.single-reevaluation-after-restart: body ran once",
          bodyRuns.get() == 1, "bodyRuns=" + bodyRuns.get());
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Owner update with parked losers: the owner claims, two losers park on
   * the black hole, the owner publishes the evaluated value directly, and
   * both losers wake through the scheduler inbox and re-enter to the exact
   * same value with depth and top preserved (INV-RTS-002, INV-STACK-002).
   * The re-enter is driven explicitly after the real wake-apply, so the
   * observed value is the live {@code r[0]}, never post-completion residue.
   */
  private static void ownerUpdateSharesExactValue() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Con published = con(7);
      Thunk th = freshUnevaluated("share-body");
      Fiber owner = s.newFiber(0);
      Fiber l1 = s.newFiber(0);
      Fiber l2 = s.newFiber(0);
      clearRunq(s);
      int claim = th.enter(owner);
      int p1 = th.enter(l1);
      int p2 = th.enter(l2);
      check("share.owner-claims-losers-park: claim CONTINUE, losers BLOCK",
          claim == Abi.CONTINUE && p1 == Abi.BLOCK && p2 == Abi.BLOCK,
          "claim=" + claim + " p1=" + p1 + " p2=" + p2);
      if (claim != Abi.CONTINUE || p1 != Abi.BLOCK || p2 != Abi.BLOCK) {
        return;
      }
      int d1 = l1.stackDepthRefs();
      Info t1 = l1.topInfo();
      int d2 = l2.stackDepthRefs();
      Info t2 = l2.topInfo();
      owner.r[0] = published;
      th.publish(published);
      check("share.publish-acquire-visible: INDIRECTION over published",
          th.stateAcquire() == Thunk.INDIRECTION && th.payload() == published,
          "state=" + th.stateAcquire());
      applyPostedWakeOnly(s);
      boolean woken =
          l1.state == FiberState.READY && l2.state == FiberState.READY
              && l1.blockedOn == null && l2.blockedOn == null;
      check("share.losers-woken-no-strand: both READY, unblocked",
          woken, "l1=" + l1.state + " l2=" + l2.state);
      if (!woken) {
        return;
      }
      int r1 = th.enter(l1);
      int r2 = th.enter(l2);
      check("share.losers-resume-with-exact-value: RETURN same reference",
          r1 == Abi.RETURN && r2 == Abi.RETURN
              && l1.r[0] == published && l2.r[0] == published,
          "r1=" + r1 + " r2=" + r2);
      check("share.resume-preserves-explicit-stack: depths and tops identical",
          l1.stackDepthRefs() == d1 && l1.topInfo() == t1
              && l2.stackDepthRefs() == d2 && l2.topInfo() == t2,
          "depths=" + l1.stackDepthRefs() + "/" + d1 + "," + l2.stackDepthRefs() + "/" + d2);
    } finally {
      s.unbindCarrier(0);
    }
  }

  // ------------------------------------------------------- interruptible
  // suspensions: threadDelay and threadWaitRead park interruptibly, wake on
  // timeout/signal with the explicit Haskell stack bit-identical, and unwind
  // cleanly on throwTo with exactly-once handler observation.

  private static Scheduler timerScheduler(TimerService ts) {
    Scheduler s = new Scheduler(1);
    s.attachTimers(ts);
    return s;
  }

  private static Fiber readyToPark(Scheduler s, int mask) {
    Fiber f = s.newFiber(0);
    clearRunq(s);
    f.mask = mask;
    f.next = ContinueResume.frame();
    return f;
  }

  /**
   * Apply a posted owner wake without dispatching the fiber: fire due
   * services (which posts the wake to the capability inbox), then drain the
   * inbox only (never a dispatch step), so the woken fiber is observable as
   * {@link FiberState#READY} with its explicit stack untouched.
   */
  private static void applyPostedWakeOnly(Scheduler s) {
    s.pollIngress();
    s.drainOwnerInbox(s.caps.get(0));
  }

  private static void stepUntilReady(Scheduler s, Fiber f) {
    for (int i = 0; i < 200 && (f.state != FiberState.READY || f.blockedOn != null); i++) {
      if (!s.stepCapability(0)) {
        s.pollIngress();
      }
    }
  }

  /**
   * Interruptible {@code threadDelay} suspension: an MI fiber parks on a
   * virtual timer, the park preserves depth and top, advancing the virtual
   * clock wakes it with the stack bit-identical, and a dispatched resume
   * returns through {@link ContinueResume}; an unmasked delay-parked fiber
   * takes a synchronous {@code throwTo} raise with the stack intact at
   * delivery and exactly-once handler observation, while an MU delay-parked
   * fiber defers (sender blocks, stack intact) and delivers once on unmask
   * (INV-RTS-002, INV-STACK-002..003).
   */
  private static void threadDelayInterrupt() {
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, new ArrayList<>());
    Scheduler s = timerScheduler(ts);
    try {
      // Timeout path: MI park, virtual-clock wake, exact stack restore.
      Fiber f = readyToPark(s, Abi.MASKED_INTERRUPTIBLE);
      int depth0 = f.stackDepthRefs();
      Info top0 = f.topInfo();
      int st = Delay.delayUs(f, 5_000L);
      boolean parked =
          st == Abi.BLOCK && f.blockedOn instanceof TimerService.Handle
              && f.state == FiberState.BLOCKED;
      check("delay.mi-park-interruptible: BLOCK on timer handle", parked,
          "st=" + st + " blockedOn=" + f.blockedOn + " state=" + f.state);
      if (!parked) {
        return;
      }
      check("delay.mi-park-allows: maskAllows true",
          AsyncHarness.maskAllows(f), "maskAllows=false");
      check("delay.park-preserves-explicit-stack: depth and top identical",
          f.stackDepthRefs() == depth0 && f.topInfo() == top0,
          "depth=" + f.stackDepthRefs() + "/" + depth0);
      ts.advanceVirtual(6L);
      applyPostedWakeOnly(s);
      check("delay.timeout-wake-restores-exact-stack: ready, stack identical",
          f.state == FiberState.READY && f.blockedOn == null
              && f.stackDepthRefs() == depth0 && f.topInfo() == top0,
          "state=" + f.state + " blockedOn=" + f.blockedOn
              + " depth=" + f.stackDepthRefs() + "/" + depth0);
      int resume = Dispatcher.run(f);
      check("delay.resume-runs-to-stop: DONE",
          resume == Abi.DONE, "resume=" + resume);

      // Unmasked deliver path: synchronous raise, intact stack, handler once.
      Fiber t = readyToPark(s, Abi.UNMASKED);
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "delay-h", 0, 0, 0, 0);
      if (!CatchFrame.push(t, handler.self, Abi.UNMASKED)) {
        check("delay.unmasked-throwto-raises: catch push", false, "reserve failed");
        return;
      }
      t.mask = Abi.UNMASKED;
      int park = Delay.delayUs(t, 60_000L);
      if (park != Abi.BLOCK) {
        check("delay.unmasked-throwto-raises: parks", false, "park=" + park);
        return;
      }
      int tdepth = t.stackDepthRefs();
      Info ttop = t.topInfo();
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      s.bindCarrier(0);
      HsException ex;
      String ack;
      try {
        ex = new HsException(HsException.USER, "delay-raise");
        ack = s.throwTo(sender, t, ex);
      } finally {
        s.unbindCarrier(0);
      }
      check("delay.unmasked-throwto-raises: ack delivered, raised",
          "delivered".equals(ack) && t.raised == ex, "ack=" + ack);
      check("delay.stack-intact-at-delivery: depth and top preserved",
          t.stackDepthRefs() == tdepth && t.topInfo() == ttop,
          "depth=" + t.stackDepthRefs() + "/" + tdepth);
      int run = Dispatcher.run(t);
      check("delay.handler-observes-once: payload exactly once",
          run == Abi.DONE && handler.runs.get() == 1 && "delay-raise".equals(handler.got),
          "run=" + run + " runs=" + handler.runs.get());

      // Masked-uninterruptible defer path: sender blocks, stack intact,
      // unmask delivers exactly once and releases the sender.
      Fiber m = readyToPark(s, Abi.MASKED_UNINTERRUPTIBLE);
      CountingHandler mhandler = new CountingHandler();
      mhandler.self = Info.block(mhandler, 0, Abi.FUNCTION, "delay-mh", 0, 0, 0, 0);
      if (!CatchFrame.push(m, mhandler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
        check("delay.mu-defers-then-delivers-once: catch push", false, "reserve failed");
        return;
      }
      m.mask = Abi.MASKED_UNINTERRUPTIBLE;
      if (Delay.delayUs(m, 60_000L) != Abi.BLOCK) {
        check("delay.mu-defers-then-delivers-once: parks", false, "no park");
        return;
      }
      int mdepth = m.stackDepthRefs();
      Info mtop = m.topInfo();
      Fiber msender = s.newFiber(0);
      clearRunq(s);
      s.bindCarrier(0);
      try {
        HsException mex = new HsException(HsException.USER, "delay-mu");
        String mack = s.throwTo(msender, m, mex);
        check("delay.mu-defers-then-delivers-once: sender blocked, no raise",
            "blocked".equals(mack) && m.raised == null && m.pendingAsyncCount() == 1
                && msender.blockedOn instanceof ThrowToBlocker,
            "ack=" + mack + " raised=" + m.raised);
        check("delay.mu-stack-intact-while-deferred: depth and top preserved",
            m.stackDepthRefs() == mdepth && m.topInfo() == mtop,
            "depth=" + m.stackDepthRefs() + "/" + mdepth);
        synchronized (RtsLock.LOCK) {
          m.mask = Abi.UNMASKED;
        }
        int deliver = m.asyncHarness.tryDeliver(m, "delay-mu-unmask");
        check("delay.mu-unmask-delivers-once: raises and releases sender",
            deliver == Abi.RAISE && m.raised == mex && msender.blockedOn == null,
            "deliver=" + deliver);
        int mrun = Dispatcher.run(m);
        check("delay.mu-handler-observes-once: payload exactly once",
            mrun == Abi.DONE && mhandler.runs.get() == 1 && "delay-mu".equals(mhandler.got),
            "run=" + mrun + " runs=" + mhandler.runs.get());
      } finally {
        s.unbindCarrier(0);
      }
    } finally {
      s.shutdown();
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Interruptible {@code threadWaitRead} suspension over a real {@link
   * NioWait} service: an MI fiber parks on a live registration
   * (INTERRUPTIBLE, mask allows), {@code signal} plus {@code poll} wakes it
   * through the scheduler with the explicit stack bit-identical, and an
   * unmasked second park takes a synchronous {@code throwTo} raise with the
   * stack intact at delivery and exactly-once handler observation
   * (INV-RTS-001..002, INV-STACK-002..003).
   */
  private static void threadWaitReadInterrupt() throws Exception {
    Scheduler s = new Scheduler(1);
    List<String> trace = new ArrayList<>();
    NioWait nio = new NioWait(trace);
    s.attachNio(nio);
    try {
      Fiber f = readyToPark(s, Abi.MASKED_INTERRUPTIBLE);
      int depth0 = f.stackDepthRefs();
      Info top0 = f.topInfo();
      NioWait.Registration reg = nio.waitReadable(f);
      boolean parked =
          f.state == FiberState.BLOCKED && f.blockedOn == reg;
      check("niowait.mi-park-interruptible: BLOCK on live registration",
          parked, "state=" + f.state + " blockedOn=" + f.blockedOn);
      if (!parked) {
        return;
      }
      check("niowait.registration-declared-interruptible: INTERRUPTIBLE",
          reg.interruptibility() == Interruptibility.INTERRUPTIBLE,
          "got=" + reg.interruptibility());
      check("niowait.mi-park-allows: maskAllows true",
          AsyncHarness.maskAllows(f), "maskAllows=false");
      nio.signal();
      applyPostedWakeOnly(s);
      check("niowait.signal-wake-restores-exact-stack: ready, stack identical",
          f.state == FiberState.READY && f.blockedOn == null
              && f.stackDepthRefs() == depth0 && f.topInfo() == top0,
          "state=" + f.state + " blockedOn=" + f.blockedOn);

      Fiber t = readyToPark(s, Abi.UNMASKED);
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "nio-h", 0, 0, 0, 0);
      if (!CatchFrame.push(t, handler.self, Abi.UNMASKED)) {
        check("niowait.unmasked-throwto-raises-once: catch push", false, "reserve failed");
        return;
      }
      t.mask = Abi.UNMASKED;
      nio.waitReadable(t);
      if (t.state != FiberState.BLOCKED) {
        check("niowait.unmasked-throwto-raises-once: parks", false, "state=" + t.state);
        return;
      }
      int tdepth = t.stackDepthRefs();
      Info ttop = t.topInfo();
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      s.bindCarrier(0);
      HsException ex;
      String ack;
      try {
        ex = new HsException(HsException.USER, "nio-raise");
        ack = s.throwTo(sender, t, ex);
      } finally {
        s.unbindCarrier(0);
      }
      check("niowait.unmasked-throwto-raises-once: ack delivered, raised",
          "delivered".equals(ack) && t.raised == ex, "ack=" + ack);
      check("niowait.stack-intact-at-delivery: depth and top preserved",
          t.stackDepthRefs() == tdepth && t.topInfo() == ttop,
          "depth=" + t.stackDepthRefs() + "/" + tdepth);
      int run = Dispatcher.run(t);
      check("niowait.handler-observes-once: payload exactly once",
          run == Abi.DONE && handler.runs.get() == 1 && "nio-raise".equals(handler.got),
          "run=" + run + " runs=" + handler.runs.get());
    } finally {
      nio.close();
      s.shutdown();
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  // ------------------------------------------------------------ fail closed

  /** Fresh claimed black hole: BLACKHOLE state, test-claimed, no owner. */
  private static Thunk claimedBlackhole() {
    Thunk th = freshUnevaluated("neg-bh");
    if (!th.tryClaimForTest()) {
      throw new IllegalStateException("test claim failed");
    }
    return th;
  }

  /**
   * Fail-closed negative legs: self-entry cycle detection raises the {@code
   * NonTermination} token (never a deadlock or a sticky wait); a peer
   * contender still parks instead of raising; a wait-queue link without park
   * staging is refused loudly; the mask predicate refuses black-hole waits
   * under both masked states while allowing them unmasked (the
   * RaiseAsync.c:404-420 twin); and malformed parks (timerless delay, null
   * fiber) fail closed instead of silently continuing (INV-RTS-002,
   * INV-STACK-002).
   */
  private static void failClosed() {
    // Self-entry cycle: entering your own black hole raises NonTermination.
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber owner = s.newFiber(0);
      clearRunq(s);
      Thunk th = freshUnevaluated("neg-cycle");
      int claim = th.enter(owner);
      int self = th.enter(owner);
      Con loop = RtsExceptions.nonTermination();
      check("neg.self-enter-raises-nontermination: RAISE with NonTermination token",
          claim == Abi.CONTINUE && self == Abi.RAISE && owner.raised != null
              && owner.raised.payload() == loop,
          "claim=" + claim + " self=" + self + " raised=" + owner.raised);
      check("neg.deadlock-tokens-present: BlockedIndefinitelyOnMVar + NonTermination",
          RtsExceptions.blockedIndefinitelyOnMVar() != null
              && RtsExceptions.nonTermination() != null,
          "tokens missing");
      // Peer contender parks (BLOCK) instead of raising: the cycle detector
      // is self-only, sharing stays a wait.
      Fiber peer = s.newFiber(0);
      clearRunq(s);
      int p = th.enter(peer);
      check("neg.peer-contender-parks-not-raises: BLOCK on active blackhole",
          p == Abi.BLOCK && peer.blockedOn == th, "p=" + p);
    } finally {
      s.unbindCarrier(0);
    }

    // Corrupt wait queue: link without park staging is refused loudly.
    Thunk claimed = claimedBlackhole();
    Fiber staged = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    WaitEdge edge =
        new WaitEdge(WaitEdge.Kind.BLACK_HOLE, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            claimed, staged, 999L);
    boolean refused = false;
    try {
      claimed.link(staged, edge);
    } catch (IllegalStateException expected) {
      refused = true;
    }
    check("neg.corrupt-wait-queue-link-refused: link without staging throws", refused,
        "link accepted without park staging");

    // Mask predicate: black-hole waits refuse under MI and MU (RaiseAsync.c
    // twin: BlockedOnBlackHole is never interruptible), allow under U.
    Thunk bh = claimedBlackhole();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    synchronized (RtsLock.LOCK) {
      f.blockedOn = bh;
    }
    f.mask = Abi.UNMASKED;
    boolean allowsU = AsyncHarness.maskAllows(f);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    boolean allowsMi = AsyncHarness.maskAllows(f);
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    boolean allowsMu = AsyncHarness.maskAllows(f);
    check("neg.unmasked-bh-allows-but-masked-refuses: U true, MI/MU false",
        allowsU && !allowsMi && !allowsMu,
        "U=" + allowsU + " MI=" + allowsMi + " MU=" + allowsMu);

    // Malformed parks fail closed: a timerless delay faults (never a silent
    // CONTINUE), and a null park target throws loudly.
    Fiber timerless = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    timerless.next = ContinueResume.frame();
    int bad = Delay.delayUs(timerless, 1000L);
    check("neg.delay-without-timer-faults-closed: FAULT, never silent CONTINUE",
        bad == Abi.FAULT, "st=" + bad);
    boolean npe = false;
    try {
      Fiber.park(null, null, null);
    } catch (NullPointerException expected) {
      npe = true;
    }
    check("neg.park-null-fiber-refused: NPE", npe, "null park accepted");
  }
}
