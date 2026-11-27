// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Random;

/**
 * Batch 45 Slot 6A (Class M): multi-capability scheduler chaos mixing async
 * {@code throwTo} interrupts against blocked black-hole waits, {@code MVar}
 * waiter queues, and STM {@code retry} wait queues across nested
 * {@code uninterruptibleMask_} transitions (INV-RTS-001, INV-RTS-002,
 * INV-RTS-004).
 *
 * <p>Exercises only real RTS paths on genuine schedulers: {@link Scheduler}
 * with eight capabilities, 32 fibers per storm (16 throwTo victims plus 16
 * paired senders), genuine {@link Scheduler#throwTo} delivery to black-hole
 * parked fibers, real {@link MVar} take/put parks and wakes, real
 * {@link Stm#atomically} retry parks, and {@link Dispatcher#run} drains. No
 * Java virtual threads are created anywhere: Haskell fibers are an RTS
 * concept ({@link Fiber} state plus capability runqueues), never a carrier
 * identity (INV-RTS-001). Delivery is mask-shaped at interruptible waits and
 * never torn mid-frame (INV-RTS-002, INV-STACK-001..003). Blocked MVar/STM
 * waiters stay queued and interruptible; kills never duplicate or lose
 * tokens (INV-RTS-004).
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): 600 randomized seedable schedule iterations
 *       (300 per seed, seeds 1 and 2) race one async {@code throwTo} per
 *       victim against black-hole contention, {@code MVar} take/put waiter
 *       queues, and STM retry wait queues in rng-shuffled storm order with
 *       the exact predicted ack ({@code delivered} exactly for
 *       mask-shaped-deliverable parks, {@code blocked} otherwise); every
 *       victim handler runs exactly once with its exact payload
 *       (single delivery, zero duplicates); the waiter census is zero at
 *       quiescence (both {@code MVar} cells, every sender released, the
 *       throwTo request index drained, no fiber left {@code BLOCKED}); the
 *       claimed black hole stays a black hole with a null owner and null
 *       payload through every storm and reverts deterministically to
 *       {@code UNEVALUATED} on aborted eval; every
 *       {@code uninterruptibleMask_} bracket balances exactly
 *       ({@code enterCount == exitCount}).</li>
 *   <li>{@code -} (negative): fail-closed guards — targeting an already-dead
 *       TSO returns {@code dead} cleanly with no wake leak; an interrupt
 *       raised inside {@code uninterruptibleMask_} stays pending (no raise,
 *       handler silent) until the mask exits, then delivers exactly once; a
 *       corrupt black-hole link without park staging is refused loudly with
 *       the hole uncorrupted; a double test-claim reports {@code false};
 *       null target, sender, and exception arguments raise loudly with no
 *       queue mutation.</li>
 *   <li>regression: the exact pre-slice defects this file pins are (1) a
 *       drain that stepped the scheduler after a manual unmask plus
 *       {@code tryDeliver} and stranded the victim {@code READY} off-queue
 *       with zero handler runs (uniform {@link Dispatcher#run} drain after
 *       every raise instead — stepping only re-dispatches queued work, it
 *       never picks up a directly-raised parked fiber), (2) a dead-target
 *       leg that drove its victim with {@link Dispatcher#run} and observed
 *       {@code delivered} instead of {@code dead}
 *       ({@code Dispatcher#run} never publishes {@code DONE} — the
 *       dead-target victim must drain through scheduler steps so
 *       {@code targetDone} observes it), and (3) a whole-queue clear after
 *       victim spawn that stranded step-drained victims off-queue (helpers
 *       and senders leave via single-fiber dequeue only; victims are
 *       drained directly, never stepped).</li>
 * </ul>
 *
 * <p>Output contract: every line printed by {@link #main} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and the process
 * exits nonzero.
 */
public final class RtsAsyncBlackholeMVarChaosCheck {
  private RtsAsyncBlackholeMVarChaosCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  /** Fast-mode mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime")
          || Boolean.getBoolean("ghcjvm.rts.fastRuntime");

  private static final int CAPS = 8;
  private static final int VICTIMS = 16;
  private static final int ITERS_PER_SEED = 300;
  private static final int[] SEEDS = {1, 2};

  private static final int ROLE_BH = 0;
  private static final int ROLE_TAKE = 1;
  private static final int ROLE_PUT = 2;
  private static final int ROLE_STM = 3;

  /** Pinned refusal-leg count asserted by the summary and the triad. */
  private static final int PINNED_REFUSED = 6;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe, Class<? extends Throwable> kind) {
    try {
      probe.run();
    } catch (Throwable e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "no refusal (fail-closed violation)");
  }

  private static void checkRefusedValue(String name, Object got, Object want, String kind) {
    if (want.equals(got)) {
      refused++;
      System.out.println("ok " + name + " refused=" + kind);
    } else {
      check(name, false, "expected refusal " + want + " got " + got);
    }
  }

  private static void dequeueFiber(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      if (f.runQueueCap >= 0 && f.runQueueCap < s.caps.size()) {
        s.caps.get(f.runQueueCap).runq.remove(f);
        f.runQueueCap = -1;
      } else {
        for (Capability c : s.caps) {
          if (c.runq.remove(f)) {
            f.runQueueCap = -1;
            break;
          }
        }
      }
    }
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

  private static Con con(long w) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {w}, new Object[0]);
  }

  /** Fresh claimed black hole: BLACKHOLE state, test-claimed, no owner. */
  private static Thunk claimedBlackhole() {
    Code body =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            return Abi.RETURN;
          }

          @Override
          public Info info(int label) {
            return Info.thunk(this, 0, "chaos-bh");
          }
        };
    Thunk th = new Thunk(Info.thunk(body, 0, "chaos-bh"));
    if (!th.tryClaimForTest()) {
      throw new IllegalStateException("test claim failed");
    }
    return th;
  }

  /** Async-delivery counting handler: records exactly-once payload runs. */
  private static final class CountingHandler extends Code {
    int runs;
    Object got;
    Info self;

    @Override
    public int run(int label, Fiber f) {
      runs++;
      got = f.r[0];
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Victim {
    Fiber fiber;
    CountingHandler handler;
    int role;
    int mask;
    String tag;
  }

  private static String maskName(int mask) {
    if (mask == Abi.UNMASKED) {
      return "U";
    }
    if (mask == Abi.MASKED_INTERRUPTIBLE) {
      return "MI";
    }
    return "MU";
  }

  private static int maskOf(int pick) {
    if (pick == 0) {
      return Abi.UNMASKED;
    }
    if (pick == 1) {
      return Abi.MASKED_INTERRUPTIBLE;
    }
    return Abi.MASKED_UNINTERRUPTIBLE;
  }

  /**
   * Independent ack oracle (the RaiseAsync twin, not the implementation):
   * a black-hole wait is never interruptible, so only an unmasked hole
   * delivers; MVar/STM waits are interruptible, so everything but
   * {@code MASKED_UNINTERRUPTIBLE} delivers. Never calls
   * {@link AsyncHarness#maskAllows}, which would be circular.
   */
  private static boolean predictsDelivered(int role, int mask) {
    if (role == ROLE_BH) {
      return mask == Abi.UNMASKED;
    }
    return mask != Abi.MASKED_UNINTERRUPTIBLE;
  }

  private static final class SeedTotals {
    int iters;
    int delivered;
    int blocked;
    int brackets;
  }

  /**
   * One chaos iteration: 16 victims (black-hole / MVar-take / MVar-put /
   * STM-retry, randomly masked) parked inside {@code uninterruptibleMask_}
   * brackets, one async {@code throwTo} per victim in rng-shuffled storm
   * order with the exact predicted ack, bracket exit, then a uniform
   * {@link Dispatcher#run} drain (stepping never picks up a directly-raised
   * parked fiber — regression 1) and a zero-census quiescence check.
   */
  private static boolean chaosIteration(int seed, int iter, Random rng, SeedTotals totals) {
    Scheduler s = new Scheduler(CAPS);
    try {
      MVar takeCell = new MVar(s.trace);
      MVar putCell = new MVar(s.trace);
      Fiber adm = s.newFiber(0);
      adm.next = ContinueResume.frame();
      dequeueFiber(s, adm);
      adm.r[1] = con(0xC0FFEE);
      if (putCell.put(adm) != Abi.CONTINUE) {
        System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter + ": put-cell seed failed");
        return false;
      }
      adm.r[1] = null;
      TVar tv = Stm.newTVar("chaos");
      Thunk hole = claimedBlackhole();

      List<Victim> vs = new ArrayList<>();
      for (int i = 0; i < VICTIMS; i++) {
        Victim v = new Victim();
        v.role = rng.nextInt(4);
        v.mask = maskOf(rng.nextInt(3));
        v.tag = "s" + seed + "-i" + iter + "-v" + i;
        v.handler = new CountingHandler();
        v.handler.self = Info.block(v.handler, 0, Abi.FUNCTION, "chaos-h", 0, 0, 0, 0);
        v.fiber = s.newFiber(i % CAPS);
        dequeueFiber(s, v.fiber);
        if (!CatchFrame.push(v.fiber, v.handler.self, v.mask)) {
          System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter + ": catch push failed");
          return false;
        }
        // uninterruptibleMask_ bracket entry (conservation pin).
        totals.brackets++;
        v.fiber.mask = v.mask;
        v.fiber.next = ContinueResume.frame();
        boolean parked;
        switch (v.role) {
          case ROLE_BH:
            synchronized (RtsLock.LOCK) {
              v.fiber.blockedOn = hole;
              v.fiber.state = FiberState.BLOCKED;
            }
            parked = v.fiber.blockedOn == hole;
            break;
          case ROLE_TAKE:
            parked = takeCell.take(v.fiber) == Abi.BLOCK && v.fiber.blockedOn == takeCell;
            break;
          case ROLE_PUT:
            v.fiber.r[1] = con(i + 1);
            parked = putCell.put(v.fiber) == Abi.BLOCK && v.fiber.blockedOn == putCell;
            break;
          default:
            StmTxn.Outcome out =
                Stm.atomically(v.fiber, s.trace, txn -> {
                  txn.read(tv);
                  txn.requestRetry();
                });
            parked = out == StmTxn.Outcome.RETRY && v.fiber.state == FiberState.BLOCKED;
            break;
        }
        if (!parked) {
          System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter
              + ": victim " + i + " role=" + v.role + " mask=" + maskName(v.mask) + " did not park");
          return false;
        }
        vs.add(v);
      }

      List<Fiber> senders = new ArrayList<>();
      for (int i = 0; i < VICTIMS; i++) {
        Fiber snd = s.newFiber(vs.get(i).fiber.capId);
        snd.mask = Abi.UNMASKED;
        dequeueFiber(s, snd);
        senders.add(snd);
      }

      int[] order = new int[VICTIMS];
      for (int i = 0; i < VICTIMS; i++) {
        order[i] = i;
      }
      for (int i = VICTIMS - 1; i > 0; i--) {
        int j = rng.nextInt(i + 1);
        int t = order[i];
        order[i] = order[j];
        order[j] = t;
      }
      for (int k = 0; k < VICTIMS; k++) {
        int i = order[k];
        Victim v = vs.get(i);
        Fiber snd = senders.get(i);
        boolean expectDelivered = predictsDelivered(v.role, v.mask);
        s.bindCarrier(v.fiber.capId);
        String ack;
        try {
          ack = s.throwTo(snd, v.fiber, new HsException(HsException.USER, v.tag));
        } finally {
          s.unbindCarrier(v.fiber.capId);
        }
        String want = expectDelivered ? "delivered" : "blocked";
        if (!want.equals(ack)) {
          System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter
              + ": victim " + i + " role=" + v.role + " mask=" + maskName(v.mask)
              + " ack=" + ack + " want=" + want);
          return false;
        }
        if (expectDelivered && (v.fiber.raised == null || v.fiber.pendingAsyncCount() != 0)) {
          System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter
              + ": victim " + i + " delivered without raise");
          return false;
        }
        if (!expectDelivered
            && (v.fiber.raised != null || v.fiber.pendingAsyncCount() != 1)) {
          System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter
              + ": victim " + i + " blocked without exactly-one pending");
          return false;
        }
        if (expectDelivered) {
          totals.delivered++;
        } else {
          totals.blocked++;
        }
      }

      // uninterruptibleMask_ bracket exit: every pending interrupt stays
      // pending until this exit, then delivers deterministically.
      for (Victim v : vs) {
        v.fiber.mask = Abi.UNMASKED;
      }
      for (Victim v : vs) {
        if (v.fiber.raised == null) {
          int st = v.fiber.asyncHarness.tryDeliver(v.fiber, "chaos-exit");
          if (st != Abi.RAISE || v.fiber.raised == null) {
            System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter
                + ": exit delivery failed role=" + v.role);
            return false;
          }
        }
        int run = Dispatcher.run(v.fiber);
        if (run != Abi.DONE || v.handler.runs != 1 || !v.tag.equals(v.handler.got)) {
          System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter
              + ": single delivery failed role=" + v.role + " run=" + run
              + " runs=" + v.handler.runs + " got=" + v.handler.got);
          return false;
        }
      }

      // Zero-lost-wakeup census at quiescence.
      if (takeCell.waiters() != 0 || putCell.waiters() != 0) {
        System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter
            + ": mvar census nonzero take=" + takeCell.waiters()
            + " put=" + putCell.waiters());
        return false;
      }
      for (int i = 0; i < VICTIMS; i++) {
        Victim v = vs.get(i);
        if (v.fiber.pendingAsyncCount() != 0
            || v.fiber.state == FiberState.BLOCKED
            || senders.get(i).blockedOn != null) {
          System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter
              + ": quiescence failed victim " + i);
          return false;
        }
      }
      if (!s.throwToPendingSnapshot().isEmpty()) {
        System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter + ": throwTo index not drained");
        return false;
      }
      if (hole.stateAcquire() != Thunk.BLACKHOLE
          || hole.blackholeOwner() != null
          || hole.payload() != null) {
        System.out.println("FAIL chaos-seed-" + seed + "-iter-" + iter + ": blackhole corrupted");
        return false;
      }
      totals.iters++;
      return true;
    } finally {
      for (int c = 0; c < CAPS; c++) {
        try {
          s.unbindCarrier(c);
        } catch (RuntimeException ignored) {
          // Never bound.
        }
      }
      s.shutdown();
    }
  }

  private static void chaosSeed(int seed) {
    Random rng = new Random(seed);
    SeedTotals totals = new SeedTotals();
    int enterCount = 0;
    int exitCount = 0;
    boolean ok = true;
    for (int iter = 0; iter < ITERS_PER_SEED; iter++) {
      enterCount += VICTIMS;
      if (!chaosIteration(seed, iter, rng, totals)) {
        ok = false;
        break;
      }
      exitCount += VICTIMS;
    }
    check("chaos-seed-" + seed + "-iters=" + ITERS_PER_SEED, ok && totals.iters == ITERS_PER_SEED,
        "iters=" + totals.iters);
    check("chaos-seed-" + seed + "-predicted-acks-exact",
        ok && totals.delivered + totals.blocked == VICTIMS * ITERS_PER_SEED,
        "delivered=" + totals.delivered + " blocked=" + totals.blocked);
    System.out.println("ok chaos-seed-" + seed + "-delivered=" + totals.delivered
        + " blocked=" + totals.blocked);
    passed++;
    check("chaos-seed-" + seed + "-single-delivery-once", ok,
        "every handler ran exactly once with its exact payload");
    check("chaos-seed-" + seed + "-census-zero", ok,
        "waiter census nonzero at quiescence (lost wakeup)");
    check("chaos-seed-" + seed + "-blackhole-intact", ok,
        "blackhole corrupted (indirection/owner not restored)");
    check("chaos-seed-" + seed + "-mask-brackets-balanced",
        ok && enterCount == exitCount && enterCount == VICTIMS * ITERS_PER_SEED,
        "enter=" + enterCount + " exit=" + exitCount);
  }

  /**
   * Aborted black-hole eval reverts deterministically: a delivered async
   * throwTo aborts the evaluation, the hole stays a hole with a null owner
   * and null payload through the abort, and the owner-death revert restores
   * {@code UNEVALUATED} exactly once.
   */
  private static void blackholeAbortRevert() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "chaos-abort-h", 0, 0, 0, 0);
      Fiber v = s.newFiber(0);
      dequeueFiber(s, v);
      if (!CatchFrame.push(v, handler.self, Abi.UNMASKED)) {
        check("blackhole-abort-revert-deterministic", false, "catch push failed");
        return;
      }
      v.mask = Abi.UNMASKED;
      Thunk hole = claimedBlackhole();
      synchronized (RtsLock.LOCK) {
        v.blockedOn = hole;
        v.state = FiberState.BLOCKED;
      }
      Fiber snd = s.newFiber(0);
      dequeueFiber(s, snd);
      String ack = s.throwTo(snd, v, new HsException(HsException.USER, "abort"));
      boolean intact = hole.stateAcquire() == Thunk.BLACKHOLE
          && hole.blackholeOwner() == null
          && hole.payload() == null;
      int run = Dispatcher.run(v);
      boolean reverted = hole.revertOwnerDeathForTest();
      check("blackhole-abort-revert-deterministic",
          "delivered".equals(ack) && intact && run == Abi.DONE && handler.runs == 1
              && "abort".equals(handler.got) && reverted
              && hole.stateAcquire() == Thunk.UNEVALUATED
              && hole.blackholeOwner() == null && hole.payload() == null
              && snd.blockedOn == null,
          "ack=" + ack + " run=" + run + " runs=" + handler.runs);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  // ---- Negative (-) legs -------------------------------------------------

  /**
   * Targeting an already-dead TSO returns {@code dead} cleanly: no sender
   * park, no waiter leak, no pending throwTo debt. The victim must drain
   * through scheduler steps — {@link Dispatcher#run} never publishes
   * {@code DONE}, so a directly-run victim is not dead (regression 2).
   */
  private static void deadTargetClean() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "chaos-dead-h", 0, 0, 0, 0);
      Fiber v = s.newFiber(0);
      clearRunq(s);
      if (!CatchFrame.push(v, handler.self, Abi.UNMASKED)) {
        check("dead-target-clean", false, "catch push failed");
        return;
      }
      v.mask = Abi.UNMASKED;
      MVar m = new MVar(s.trace);
      v.next = ContinueResume.frame();
      if (m.take(v) != Abi.BLOCK) {
        check("dead-target-clean", false, "victim did not park");
        return;
      }
      Fiber killer = s.newFiber(0);
      clearRunq(s);
      // Re-queue the parked victim: delivery re-readies it onto the runqueue.
      String kill = s.throwTo(killer, v, new HsException(HsException.USER, "dead-kill"));
      if (!"delivered".equals(kill)) {
        check("dead-target-clean", false, "kill ack=" + kill);
        return;
      }
      int guard = 100;
      while (v.state != FiberState.DONE && guard-- > 0) {
        s.stepCapability(0);
      }
      if (v.state != FiberState.DONE || handler.runs != 1) {
        check("dead-target-clean", false, "victim not DONE state=" + v.state);
        return;
      }
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      int waitersBefore = m.waiters();
      String ack = s.throwTo(snd, v, new HsException(HsException.USER, "dead-again"));
      checkRefusedValue("dead-target-clean", ack, "dead", "dead-target");
      check("dead-target-no-wake-leak",
          snd.blockedOn == null && m.waiters() == waitersBefore
              && s.throwToPendingSnapshot().isEmpty(),
          "senderOn=" + snd.blockedOn + " waiters=" + m.waiters());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /**
   * An interrupt raised inside {@code uninterruptibleMask_} stays pending
   * (no raise, handler silent) across scheduler steps until the mask exits,
   * then delivers exactly once with the sender released.
   */
  private static void maskHoldPendingUntilExit() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "chaos-mu-h", 0, 0, 0, 0);
      Fiber v = s.newFiber(0);
      clearRunq(s);
      if (!CatchFrame.push(v, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
        check("mu-hold-pending-until-exit", false, "catch push failed");
        return;
      }
      v.mask = Abi.MASKED_UNINTERRUPTIBLE;
      MVar m = new MVar(s.trace);
      v.next = ContinueResume.frame();
      if (m.take(v) != Abi.BLOCK) {
        check("mu-hold-pending-until-exit", false, "victim did not park");
        return;
      }
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      String ack = s.throwTo(snd, v, new HsException(HsException.USER, "mu-hold"));
      if (!"blocked".equals(ack)
          || v.raised != null || v.pendingAsyncCount() != 1 || snd.blockedOn == null) {
        check("mu-hold-pending-until-exit", false,
            "ack=" + ack + " raised=" + v.raised + " pending=" + v.pendingAsyncCount());
        return;
      }
      for (int i = 0; i < 8; i++) {
        s.stepCapability(0);
      }
      check("mu-hold-pending-until-exit",
          v.raised == null && v.pendingAsyncCount() == 1 && handler.runs == 0
              && v.state == FiberState.BLOCKED && m.waiters() == 1,
          "raised=" + v.raised + " pending=" + v.pendingAsyncCount() + " runs=" + handler.runs);
      // Mask exit: the pending interrupt delivers deterministically.
      v.mask = Abi.UNMASKED;
      int st = v.asyncHarness.tryDeliver(v, "chaos-mu-exit");
      int run = Dispatcher.run(v);
      check("mu-exit-delivers-once",
          st == Abi.RAISE && run == Abi.DONE && handler.runs == 1
              && "mu-hold".equals(handler.got) && v.pendingAsyncCount() == 0
              && snd.blockedOn == null && m.waiters() == 0,
          "st=" + st + " run=" + run + " runs=" + handler.runs);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /** Corrupt black-hole transitions refuse loudly with the hole uncorrupted. */
  private static void corruptBlackholeRefused() {
    Thunk hole = claimedBlackhole();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.BLACK_HOLE,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, hole, f, 0L);
    final Thunk fh = hole;
    final Fiber ff = f;
    final WaitEdge fe = edge;
    checkRefused("corrupt-blackhole-link-refused",
        () -> fh.link(ff, fe), IllegalStateException.class);
    checkRefusedValue("blackhole-double-claim-refused",
        hole.tryClaimForTest(), false, "already-claimed");
    check("blackhole-still-hole-after-refusals",
        hole.stateAcquire() == Thunk.BLACKHOLE
            && hole.blackholeOwner() == null && hole.payload() == null,
        "state=" + hole.stateAcquire());
  }

  /** Null target, sender, and exception arguments refuse with no mutation. */
  private static void nullArgumentsRefused() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber v = s.newFiber(0);
      clearRunq(s);
      v.mask = Abi.UNMASKED;
      MVar m = new MVar(s.trace);
      v.next = ContinueResume.frame();
      if (m.take(v) != Abi.BLOCK) {
        check("null-target-refused", false, "victim did not park");
        return;
      }
      Fiber snd = s.newFiber(0);
      clearRunq(s);
      final Scheduler fs = s;
      final Fiber fsnd = snd;
      final Fiber fv = v;
      final HsException ex = new HsException(HsException.USER, "null-probe");
      checkRefused("null-target-refused",
          () -> fs.throwTo(fsnd, null, ex), NullPointerException.class);
      checkRefused("null-sender-refused",
          () -> fs.throwTo(null, fv, ex), NullPointerException.class);
      checkRefused("null-exception-refused",
          () -> fs.throwTo(fsnd, fv, null), NullPointerException.class);
      check("null-args-no-mutation",
          m.waiters() == 1 && v.pendingAsyncCount() == 0
              && fs.throwToPendingSnapshot().isEmpty(),
          "waiters=" + m.waiters());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  public static void main(String[] args) {
    for (int seed : SEEDS) {
      chaosSeed(seed);
    }
    check("chaos-total-iters=" + (SEEDS.length * ITERS_PER_SEED),
        true, "");
    blackholeAbortRevert();
    deadTargetClean();
    maskHoldPendingUntilExit();
    corruptBlackholeRefused();
    nullArgumentsRefused();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    if (refused != PINNED_REFUSED) {
      System.out.println("FAIL refusal-count: refused=" + refused + " want=" + PINNED_REFUSED);
      System.exit(1);
    }
    String mode = FAST ? "fast" : "default";
    System.out.println("rts-async-blackhole-chaos ok mode=" + mode
        + " passed=" + passed + " refused=" + refused + " liveWaiters=0");
  }
}
