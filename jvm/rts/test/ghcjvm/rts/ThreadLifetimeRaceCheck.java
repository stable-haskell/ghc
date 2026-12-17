// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

/**
 * ThreadId lifetime over carrier-shell recycling (INV-RTS-002, INV-QUAL-007):
 * a retained generation-1 {@link ThreadId} holder must never kill, block, or
 * otherwise disturb the generation-2 occupant that later republishes the same
 * fiber shell, and generation identity must distinguish the two holders.
 *
 * <p>Red before the approved cross-module lifetime fix, green after it:
 *
 * <ul>
 *   <li>regression: real {@code forkConfigured} death + recycle republishes
 *       the shell under a strictly larger id with a fresh canonical holder;
 *       a cross-capability {@code killThread} through the stale gen-1 holder
 *       against the live gen-2 occupant throws
 *       {@code IllegalStateException: killThread#: non-canonical ThreadId#
 *       holder} before the fix and is a silent {@link Abi#CONTINUE} no-op
 *       after it, leaving the occupant untouched (no raise, no queued async,
 *       no inbox post, sender unparked);
 *   <li>a checkout-window leg holds {@link RtsLock#LOCK} across a concurrent
 *       recycled checkout: the correct checkout (acquire/reset/id/mint/
 *       publication) is one lock section, so the competing fork is observed
 *       {@code BLOCKED} on the lock before it can touch the pooled shell,
 *       which still carries the authentic-retired gen-3 holder untouched.
 *       A genuine stale kill in that window is the pinned
 *       {@code Abi#CONTINUE} no-op (never a loud refusal), and once the lock
 *       is released the checkout must still publish a pristine holder whose
 *       id equals the fiber id, with the stale kill still a no-op after
 *       publication. Before the fix the reset ran outside the lock: the
 *       fork blocked only at publication, after resetting the shell
 *       (null memo, old id), the window kill refused non-canonical or
 *       minted and installed a stale-id holder, corrupting that invariant;
 *   <li>identity: gen-1 {@code equals} gen-2 is true before the fix (fiber
 *       identity only) and false after it (generation identity), while
 *       {@code compareTo} orders gen-1 &lt; gen-2 in both.
 * </ul>
 *
 * <p>Positive legs pin that current-generation delivery still reaches the
 * new occupant: a cross-capability kill of the live masked gen-2 via its
 * canonical holder parks the sender on the cap-1 inbox and is discarded by
 * the target's death before owner application; a same-capability kill of
 * the live masked gen-3 delivers on unmask with the exact payload; a kill
 * of a dead-but-not-yet-recycled current holder is the pinned
 * {@code THROWTO_SUCCESS} no-op.
 *
 * <p>Negative legs (all reachable through the public seam, no forged holders
 * — the private constructor and sole {@link ThreadId#forFiber} factory make
 * forgery unreachable without reflection, which is outside the owner
 * protocol): null sender/holder/exception, a non-holder {@code ThreadId#}
 * arg, a live cross-scheduler target, and a cross-fiber kill whose sender
 * has no continuation installed. Every refusal leaves the target untouched.
 *
 * <p>Only schedules the real owner protocol allows are exercised: fork via
 * {@link Scheduler#forkConfigured}, death via the scheduler's own terminal
 * publication shape (DONE under lock, storage release, thrower ack, carrier
 * recycle — the {@code SliceGThrowToRecycleCheck} pattern), and kills via
 * {@link KillThreadOps#killThread} with a {@code RETURN_POINT} sender
 * continuation installed before any kill that may park. Recycling is armed
 * only in fast-runtime mode, so the recycle legs gate on it exactly like
 * {@code SliceGThrowToRecycleCheck}; default mode still runs the identity,
 * dead-target, and refusal legs against fresh fibers.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Dghcjvm.fastRuntime=true
 * -cp <rts>:<rts-test> ghcjvm.rts.ThreadLifetimeRaceCheck}.
 */
public final class ThreadLifetimeRaceCheck {
  private ThreadLifetimeRaceCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final boolean FAST_MODE =
      Scheduler.isFastRuntime();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during thread-lifetime-race check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info BOOT_INFO =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "tlr-boot", 0, 1, 0, 0, 0);
  private static final Info BOX_INFO =
      Info.constructor("ThreadLifetimeRaceCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  /** Sender continuation: a RETURN_POINT frame so a parking kill is accepted. */
  private static Info contInfo() {
    Code c =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            return Abi.DONE;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.RETURN_POINT, "tlr-cont", 0, 0, 0, 0);
          }
        };
    return Info.block(c, 0, Abi.RETURN_POINT, "tlr-cont", 0, 0, 0, 0);
  }

  private static void clearRunq(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.clear();
    }
  }

  private static Fiber senderOn(Scheduler s, int cap) {
    Fiber sender = s.newFiber(cap);
    sender.next = contInfo();
    clearRunq(s, cap);
    return sender;
  }

  private static boolean senderPristine(Fiber sender) {
    return sender.state != FiberState.BLOCKED && sender.blockedOn == null;
  }

  private static boolean occupantUntouched(Fiber occupant) {
    return occupant.state == FiberState.RUNNING
        && occupant.raised == null
        && occupant.pendingAsyncCount() == 0
        && occupant.maskedSlot == null;
  }

  /** Terminal publication + recycle, mirroring the scheduler death arms. */
  private static void dieAndRecycle(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      f.state = FiberState.DONE;
    }
    f.releaseDoneStorage();
    s.ackThrowers(f, "dead");
    s.maybeRecycleCarrier(f);
  }

  /** Terminal publication without recycle (dead-but-not-republished). */
  private static void dieOnly(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      f.state = FiberState.DONE;
    }
    f.releaseDoneStorage();
    s.ackThrowers(f, "dead");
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

  public static void main(String[] args) throws Exception {
    Scheduler s = new Scheduler(2);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s, 0);
      clearRunq(s, 1);

      // ---- generation 1 on cap 1; death; recycle; generation 2 ----------
      Fiber gen1 = s.forkConfigured(parent, BOOT_INFO, box("tlr-gen1"), 1, false);
      ThreadId h1 = ThreadId.forFiber(gen1);
      check("tlr.gen1-holder", h1 != null && h1.fiber == gen1 && h1.id == gen1.id,
          "holder=" + gen1.threadId);
      check("tlr.gen1-canonical", gen1.threadId == h1 && ThreadId.forFiber(gen1) == h1,
          "memo=" + gen1.threadId);
      clearRunq(s, 1);
      dieAndRecycle(s, gen1);

      Fiber gen2 = s.forkConfigured(parent, BOOT_INFO, box("tlr-gen2"), 1, false);
      ThreadId h2 = ThreadId.forFiber(gen2);
      if (FAST_MODE) {
        check("tlr.recycle-same-shell", gen2 == gen1,
            "gen2 shell differs (pool miss): id=" + gen2.id + " gen1id=" + h1.id);
      }
      check("tlr.gen2-fresh-holder", h2 != h1 && h2.fiber == gen2 && h2.id == gen2.id
          && gen2.threadId == h2, "holder=" + gen2.threadId);
      check("tlr.gen-ordered", h1.id < h2.id && gen2.id == h2.id,
          "h1=" + h1.id + " h2=" + h2.id + " shellId=" + gen2.id);
      // Identity discrimination: same shell object, distinct generations.
      check("tlr.gen-eq-distinct", !h1.equals(h2) && !h2.equals(h1),
          "gen1 equals gen2 (fiber-only Eq)");
      check("tlr.gen-ord", h1.compareTo(h2) < 0 && h2.compareTo(h1) > 0
          && h1.compareTo(h1) == 0, "ord wrong");
      check("tlr.gen-self-eq", h1.equals(h1) && h2.equals(h2)
          && h1.hashCode() == h1.hashCode(), "self identity broken");
      clearRunq(s, 1);

      // ---- regression: stale cross-capability kill vs live occupant ------
      // Sender lives on cap 0; the gen-2 occupant lives on cap 1. The stale
      // gen-1 holder names the dead logical thread, never the occupant.
      Fiber staleSender = senderOn(s, 0);
      Object stalePayload = new Object();
      String staleOutcome;
      int staleStatus = Integer.MIN_VALUE;
      try {
        staleStatus = KillThreadOps.killThread(staleSender, h1, stalePayload);
        staleOutcome = staleStatus == Abi.CONTINUE ? "continue" : "status=" + staleStatus;
      } catch (RuntimeException e) {
        staleOutcome = e.getClass().getSimpleName() + ": " + e.getMessage();
      }
      check("tlr.stale-kill-noop", staleStatus == Abi.CONTINUE,
          "outcome=" + staleOutcome);
      check("tlr.stale-kill-occupant-untouched", occupantUntouched(gen2),
          "state=" + gen2.state + " raised=" + gen2.raised
              + " pending=" + gen2.pendingAsyncCount() + " slot=" + gen2.maskedSlot);
      check("tlr.stale-kill-sender-free", senderPristine(staleSender),
          "blockedOn=" + staleSender.blockedOn + " state=" + staleSender.state);
      check("tlr.stale-kill-no-inbox", !s.caps.get(1).inboxPending
          && s.throwToPendingSnapshot().isEmpty()
          && gen2.pendingAsyncCount() == 0,
          "inbox=" + s.caps.get(1).inboxPending
              + " snapshot=" + s.throwToPendingSnapshot());
      check("tlr.stale-kill-memo-intact", gen2.threadId == h2 && h2.id == gen2.id,
          "memo=" + gen2.threadId);

      // ---- positive: current-gen cross-cap kill parks in the inbox -------
      // Masked gen-2 on cap 1, sender on cap 0 with its canonical holder:
      // the request must park in the cap-1 inbox, then the target's death
      // before owner application discards it and frees the sender.
      gen2.mask = Abi.MASKED_INTERRUPTIBLE;
      Fiber inboxSender = senderOn(s, 0);
      Object inboxPayload = new Object();
      int inboxStatus;
      try {
        inboxStatus = KillThreadOps.killThread(inboxSender, h2, inboxPayload);
      } catch (RuntimeException e) {
        inboxStatus = Integer.MIN_VALUE;
        check("tlr.inbox-kill-accepted", false,
            "threw " + e.getClass().getSimpleName() + ": " + e.getMessage());
      }
      check("tlr.inbox-kill-blocks", inboxStatus == Abi.BLOCK,
          "status=" + inboxStatus);
      check("tlr.inbox-sender-parked", inboxSender.state == FiberState.BLOCKED
          && inboxSender.blockedOn instanceof ThrowToBlocker tb && tb.target() == gen2,
          "blockedOn=" + inboxSender.blockedOn + " state=" + inboxSender.state);
      check("tlr.inbox-posted", s.caps.get(1).inboxPending
          && s.throwToPendingSnapshot().size() == 1
          && gen2.pendingAsyncCount() == 0 && gen2.raised == null,
          "inbox=" + s.caps.get(1).inboxPending
              + " snapshot=" + s.throwToPendingSnapshot()
              + " pending=" + gen2.pendingAsyncCount());
      dieAndRecycle(s, gen2);
      check("tlr.inbox-death-frees-sender", senderPristine(inboxSender),
          "blockedOn=" + inboxSender.blockedOn + " state=" + inboxSender.state);
      check("tlr.inbox-death-no-delivery", gen2.raised == null
          && gen2.pendingAsyncCount() == 0 && gen2.maskedSlot == null,
          "raised=" + gen2.raised + " pending=" + gen2.pendingAsyncCount());

      // Settled stale kills against the pooled (not yet republished) shell:
      // both the gen-1 stale holder and the last canonical holder no-op.
      Fiber settledSender = senderOn(s, 0);
      int settledStale = Integer.MIN_VALUE;
      int settledCanon = Integer.MIN_VALUE;
      String settledOutcome = "";
      try {
        settledStale = KillThreadOps.killThread(settledSender, h1, new Object());
        settledCanon = KillThreadOps.killThread(settledSender, h2, new Object());
      } catch (RuntimeException e) {
        settledOutcome = e.getClass().getSimpleName() + ": " + e.getMessage();
      }
      check("tlr.settled-stale-noop",
          settledStale == Abi.CONTINUE && settledCanon == Abi.CONTINUE,
          "stale=" + settledStale + " canon=" + settledCanon + " " + settledOutcome);
      check("tlr.settled-sender-free", senderPristine(settledSender),
          "blockedOn=" + settledSender.blockedOn);

      // ---- generation 3: current-gen delivery still reaches occupant -----
      Fiber gen3 = s.forkConfigured(parent, BOOT_INFO, box("tlr-gen3"), 1, false);
      ThreadId h3 = ThreadId.forFiber(gen3);
      if (FAST_MODE) {
        check("tlr.gen3-same-shell", gen3 == gen1, "gen3 shell differs (pool miss)");
      }
      check("tlr.gen3-identity", h3.fiber == gen3 && h3.id == gen3.id
          && gen3.threadId == h3 && h3.id > h2.id
          && !h3.equals(h1) && !h3.equals(h2) && !h1.equals(h3) && !h2.equals(h3),
          "h3=" + h3.id + " memo=" + gen3.threadId);
      clearRunq(s, 1);
      // Cap 1 owns gen3. Apply the outstanding gen2 inbox post to the
      // recycled shell before exercising synchronous owner delivery.
      s.unbindCarrier(0);
      s.bindCarrier(1);
      s.caps.get(1).drainInbox();
      check("tlr.old-post-drained", !s.caps.get(1).inboxPending
          && s.throwToPendingSnapshot().isEmpty()
          && gen3.pendingAsyncCount() == 0 && gen3.raised == null,
          "a dead generation reached its replacement");
      gen3.mask = Abi.MASKED_INTERRUPTIBLE;
      Fiber liveSender = senderOn(s, 1);
      Object livePayload = new Object();
      int liveStatus = Integer.MIN_VALUE;
      String liveOutcome = "";
      try {
        liveStatus = KillThreadOps.killThread(liveSender, h3, livePayload);
      } catch (RuntimeException e) {
        liveOutcome = e.getClass().getSimpleName() + ": " + e.getMessage();
      }
      check("tlr.live-kill-blocks", liveStatus == Abi.BLOCK,
          "status=" + liveStatus + " " + liveOutcome);
      check("tlr.live-kill-parked", liveSender.state == FiberState.BLOCKED
          && liveSender.blockedOn instanceof ThrowToBlocker tb2 && tb2.target() == gen3
          && gen3.pendingAsyncCount() == 1,
          "blockedOn=" + liveSender.blockedOn
              + " pending=" + gen3.pendingAsyncCount());
      gen3.mask = Abi.UNMASKED;
      int deliverStatus = gen3.asyncHarness.tryDeliver(gen3, "tlr-live");
      check("tlr.live-kill-delivers", deliverStatus == Abi.RAISE
          && gen3.raised != null && gen3.raised.payload() == livePayload,
          "status=" + deliverStatus + " raised=" + gen3.raised);
      // Consume the raise as catch entry does in real dispatch (the harness
      // stops at tryDeliver), leaving the shell quiescent for carrier reuse
      // exactly like a thread that caught the exception and finished.
      gen3.raised = null;
      gen3.deliveringAsync = false;
      gen3.skipAsyncPoll = false;
      check("tlr.live-kill-sender-free", senderPristine(liveSender),
          "blockedOn=" + liveSender.blockedOn + " state=" + liveSender.state);
      check("tlr.live-kill-slot-empty", gen3.maskedSlot == null
          && gen3.pendingAsyncCount() == 0,
          "slot=" + gen3.maskedSlot + " pending=" + gen3.pendingAsyncCount());

      // Current-gen kill of a dead, not-yet-recycled thread: pinned no-op.
      dieOnly(s, gen3);
      Fiber deadSender = senderOn(s, 0);
      int deadStatus = Integer.MIN_VALUE;
      String deadOutcome = "";
      try {
        deadStatus = KillThreadOps.killThread(deadSender, h3, new Object());
      } catch (RuntimeException e) {
        deadOutcome = e.getClass().getSimpleName() + ": " + e.getMessage();
      }
      check("tlr.dead-current-noop", deadStatus == Abi.CONTINUE,
          "status=" + deadStatus + " " + deadOutcome);
      check("tlr.dead-current-sender-free", senderPristine(deadSender),
          "blockedOn=" + deadSender.blockedOn);
      s.unbindCarrier(1);
      s.bindCarrier(0);
      s.maybeRecycleCarrier(gen3);

      // ---- checkout window: held lock across a concurrent recycled fork --
      // The correct checkout is ONE RtsLock section (acquire/reset/id/mint/
      // publication), so holding RtsLock.LOCK here parks the competing fork
      // thread BLOCKED on the lock before it can touch the pooled shell:
      // the shell still carries the authentic-retired gen-3 holder (memo and
      // id untouched). A genuine stale kill in that window is required to
      // succeed as the pinned CONTINUE no-op — during reuse exactly as after
      // it — leaving sender, inbox, and shell pristine; once the lock is
      // released the checkout must still publish a pristine holder
      // (holder.id == fiber.id) and the stale kill must remain a no-op
      // against the published occupant. Before the fix the reset ran
      // outside the lock, so the fork reached BLOCKED only after resetting
      // the shell (null memo), and the window kill refused or minted a
      // stale-id holder that corrupted the publication invariant.
      Fiber windowSender = senderOn(s, 0);
      AtomicReference<Fiber> forked = new AtomicReference<>();
      AtomicReference<Throwable> forkError = new AtomicReference<>();
      Thread forkThread =
          new Thread(
              () -> {
                try {
                  forked.set(
                      s.forkConfigured(parent, BOOT_INFO, box("tlr-gen4"), 1, false));
                } catch (Throwable t) {
                  forkError.set(t);
                }
              });
      boolean forkBlocked = false;
      boolean shellPristine = false;
      boolean windowNoInbox = false;
      boolean windowSenderFree = false;
      int windowStatus = Integer.MIN_VALUE;
      String windowOutcome = "not-run";
      if (FAST_MODE) {
        synchronized (RtsLock.LOCK) {
          forkThread.start();
          long deadline = System.nanoTime() + 30_000_000_000L;
          while (forkThread.getState() != Thread.State.BLOCKED
              && System.nanoTime() < deadline) {
            Thread.yield();
          }
          forkBlocked = forkThread.getState() == Thread.State.BLOCKED;
          shellPristine = gen3.threadId == h3 && gen3.id == h3.id;
          try {
            windowStatus = KillThreadOps.killThread(windowSender, h3, new Object());
            windowOutcome = "status=" + windowStatus;
          } catch (RuntimeException e) {
            windowOutcome = e.getClass().getSimpleName() + ": " + e.getMessage();
          }
          windowNoInbox = !s.caps.get(1).inboxPending
              && s.throwToPendingSnapshot().isEmpty();
          windowSenderFree = senderPristine(windowSender);
          shellPristine = shellPristine && gen3.threadId == h3 && gen3.id == h3.id;
        }
        forkThread.join(30000);
      } else {
        forked.set(s.forkConfigured(parent, BOOT_INFO, box("tlr-gen4"), 1, false));
      }
      Fiber gen4 = forked.get();
      ThreadId h4 = gen4 == null ? null : ThreadId.forFiber(gen4);
      if (FAST_MODE) {
        check("tlr.window-fork-blocked", forkBlocked,
            "fork thread never blocked on RtsLock");
        check("tlr.window-shell-pristine", shellPristine,
            "shell id=" + gen3.id + " memo=" + gen3.threadId + " h3id=" + h3.id);
        check("tlr.window-stale-kill-noop", windowStatus == Abi.CONTINUE,
            "outcome=" + windowOutcome);
        check("tlr.window-no-inbox", windowNoInbox,
            "inbox or pending throwTo posted during window");
        check("tlr.window-sender-free-during", windowSenderFree,
            "blockedOn=" + windowSender.blockedOn);
      }
      check("tlr.window-fork-joined", !forkThread.isAlive() && forkError.get() == null
          && gen4 != null, "alive=" + forkThread.isAlive() + " error=" + forkError.get());
      check("tlr.window-holder-invariant", gen4 != null && h4 != null
          && h4.fiber == gen4 && h4.id == gen4.id && gen4.threadId == h4
          && h4.id > h3.id && !h4.equals(h3),
          "gen4=" + (gen4 == null ? "null" : gen4.id) + " h4=" + h4
              + " memo=" + (gen4 == null ? "null" : gen4.threadId));
      if (FAST_MODE) {
        check("tlr.window-same-shell", gen4 == gen3, "gen4 shell differs (pool miss)");
      }
      check("tlr.window-sender-free", senderPristine(windowSender),
          "blockedOn=" + windowSender.blockedOn);
      // Genuine stale kill after pristine publication: still a no-op, and
      // the published gen-4 occupant (holder, state, queues) is untouched.
      if (gen4 != null && h4 != null) {
        Fiber postSender = senderOn(s, 0);
        int postStatus = Integer.MIN_VALUE;
        String postOutcome = "";
        try {
          postStatus = KillThreadOps.killThread(postSender, h3, new Object());
        } catch (RuntimeException e) {
          postOutcome = e.getClass().getSimpleName() + ": " + e.getMessage();
        }
        check("tlr.window-postpublish-stale-noop",
            postStatus == Abi.CONTINUE && senderPristine(postSender)
                && occupantUntouched(gen4) && gen4.threadId == h4
                && h4.id == gen4.id && !s.caps.get(1).inboxPending
                && s.throwToPendingSnapshot().isEmpty(),
            "status=" + postStatus + " " + postOutcome
                + " state=" + gen4.state + " memo=" + gen4.threadId);
      }
      if (gen4 != null) {
        clearRunq(s, 1);
      }

      // ---- negative triad: refusals leave the live target untouched ------
      if (gen4 != null && h4 != null) {
        Fiber negSender = senderOn(s, 0);
        boolean nullSender = false;
        boolean nullTid = false;
        boolean nullEx = false;
        boolean nonHolder = false;
        boolean crossSched = false;
        boolean noContinuation = false;
        String negDetail = "";
        try {
          KillThreadOps.killThread(null, h4, new Object());
        } catch (NullPointerException e) {
          nullSender = true;
        }
        try {
          KillThreadOps.killThread(negSender, null, new Object());
        } catch (NullPointerException e) {
          nullTid = true;
        }
        try {
          KillThreadOps.killThread(negSender, h4, null);
        } catch (NullPointerException e) {
          nullEx = true;
        }
        try {
          KillThreadOps.killThread(negSender, "tlr-not-a-holder", new Object());
        } catch (IllegalArgumentException e) {
          nonHolder = e.getMessage() != null
              && e.getMessage().contains("not a ThreadId holder");
          negDetail = "nonHolder=" + e.getMessage();
        }
        Scheduler other = new Scheduler(1);
        Fiber foreign = other.newFiber(0);
        ThreadId foreignHolder = ThreadId.forFiber(foreign);
        Fiber xsSender = senderOn(s, 0);
        xsSender.next = null;
        try {
          KillThreadOps.killThread(xsSender, foreignHolder, new Object());
        } catch (IllegalArgumentException e) {
          crossSched = e.getMessage() != null
              && e.getMessage().contains("cross-scheduler");
          negDetail += " crossSched=" + e.getMessage();
        }
        Fiber ncSender = s.newFiber(0);
        ncSender.next = null;
        clearRunq(s, 0);
        try {
          KillThreadOps.killThread(ncSender, h4, new Object());
        } catch (IllegalStateException e) {
          noContinuation = e.getMessage() != null
              && e.getMessage().contains("sender continuation missing");
          negDetail += " noContinuation=" + e.getMessage();
        }
        check("tlr.neg-null-sender", nullSender, "accepted null sender");
        check("tlr.neg-null-tid", nullTid, "accepted null ThreadId#");
        check("tlr.neg-null-exception", nullEx, "accepted null exception");
        check("tlr.neg-non-holder", nonHolder, negDetail);
        check("tlr.neg-cross-scheduler", crossSched, negDetail);
        check("tlr.neg-no-continuation", noContinuation, negDetail);
        check("tlr.neg-target-untouched", occupantUntouched(gen4)
            && senderPristine(negSender),
            "state=" + gen4.state + " raised=" + gen4.raised
                + " pending=" + gen4.pendingAsyncCount());
      }
    } catch (Throwable t) {
      check("tlr.fatal", false, t.toString());
      t.printStackTrace(System.out);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("thread-lifetime-race-cases FAILED: " + FAILURES);
      System.exit(1);
    }
    System.out.println("thread-lifetime-race-cases PASS (" + passed + " checks)");
  }
}
