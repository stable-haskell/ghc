// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * ThreadId lifetime retirement triad (INV-QUAL-007; qsem001/qsemn001 shape:
 * many {@code forkIO} holders retained, then {@code mapM_ killThread} over
 * mostly-dead threads whose carrier shells have been recycled).
 *
 * <p>Regression leg drives the REAL scheduler checkout path
 * ({@code forkConfigured} + DONE + {@code maybeRecycleCarrier}): on the
 * pre-fix code the retained holder was non-canonical after recycling and
 * {@code killThread} refused (or, worse, aliased the replacement). It now
 * resolves as authentic-retired: pinned dead-target no-op, terminal
 * status/label frozen in the holder, Eq/Ord generation-exact.
 *
 * <p>Mode-aware like {@code SliceGThrowToRecycleCheck}: shell reuse (and
 * therefore retirement) only happens in fast mode
 * ({@code -Dghcjvm.fastRuntime=true} / {@code allowUserFfi}); the
 * no-op/terminal/Eq assertions hold in both modes because a merely-DONE
 * holder is also a dead target with frozen-by-DONE state.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test> ghcjvm.rts.ThreadIdLifetimeCheck}
 */
public final class ThreadIdLifetimeCheck {
  private ThreadIdLifetimeCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Scheduler.isFastRuntime();

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during threadid-lifetime check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info BOOT_INFO =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "tid-boot", 0, 1, 0, 0, 0);
  private static final Info BOX_INFO =
      Info.constructor("ThreadIdLifetimeCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Info tidInfo() {
    return Info.constructor("TidLifetime.Tid", 1, new byte[] {Abi.REP_REF},
        new String[] {"unlifted"});
  }

  private static Con.R1 tidBox(ThreadId tid) {
    return new Con.R1(tidInfo(), tid);
  }

  /** Sender continuation: a {@link Abi#RETURN_POINT} resume frame. */
  private static Info contInfo(AtomicBoolean ran) {
    Code c =
        new Code() {
          @Override
          public int run(int label, Fiber f) {
            ran.set(true);
            return Abi.DONE;
          }

          @Override
          public Info info(int label) {
            return Info.block(this, 0, Abi.RETURN_POINT, "tid-cont", 0, 0, 0, 0);
          }
        };
    return Info.block(c, 0, Abi.RETURN_POINT, "tid-cont", 0, 0, 0, 0);
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).runq.clear();
    }
  }

  private static void unbindQuietly(Scheduler s) {
    try {
      s.unbindCarrier(0);
    } catch (RuntimeException ignored) {
      // Already unbound.
    }
  }

  /** Manual DONE publication mirroring the scheduler death arms (no dispatch). */
  private static void killForRecycle(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      f.state = FiberState.DONE;
    }
    f.releaseDoneStorage();
    s.ackThrowers(f, "dead");
    s.maybeRecycleCarrier(f);
  }

  private static Fiber sender(Scheduler s) {
    Fiber snd = s.newFiber(0);
    snd.next = contInfo(new AtomicBoolean());
    return snd;
  }

  private static ThreadId forge(Fiber f) throws Exception {
    Constructor<ThreadId> ctor = ThreadId.class.getDeclaredConstructor(Fiber.class);
    ctor.setAccessible(true);
    return ctor.newInstance(f);
  }

  private static boolean throwsWith(
      Runnable r, Class<? extends Throwable> type, String messagePrefix) {
    try {
      r.run();
      return false;
    } catch (Throwable t) {
      return type.isInstance(t)
          && t.getMessage() != null
          && t.getMessage().startsWith(messagePrefix);
    }
  }

  // ---------------------------------------------------------- regression (+)

  /**
   * Real-checkout regression: gen-1 dies, shell is recycled into gen-2, then
   * gen-1's retained holder is killed (the qsem shape). Must be a pinned
   * dead-target no-op that never touches gen-2, with terminal state frozen.
   */
  private static void staleHolderAfterRealRecycle() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      Fiber snd = sender(s);
      clearRunq(s);

      Fiber c1 = s.forkConfigured(parent, BOOT_INFO, box("gen1"), 0, false);
      ThreadId h1 = c1.threadId;
      ByteArray label1 = new ByteArray(8);
      ThreadLabelOps.setLabel(h1, label1);
      // Lower-id forged duplicate minted against gen-1 (negative leg below).
      ThreadId forgedLow = forge(c1);
      check("reg.gen1-holder", h1 != null && h1.fiber == c1 && h1.id == c1.id, "h1=" + h1);
      clearRunq(s);
      killForRecycle(s, c1);
      if (FAST_MODE) {
        check("reg.gen1-retired", h1.retired, "holder not retired at check-in");
      }

      Fiber c2 = s.forkConfigured(parent, BOOT_INFO, box("gen2"), 0, false);
      ThreadId h2 = c2.threadId;
      if (FAST_MODE) {
        check("reg.same-shell", c2 == c1, "checkout did not reuse the shell");
      }
      check("reg.gen2-holder", h2 != null && h2 != h1 && h2.fiber == c2 && h2.id == c2.id,
          "h2=" + h2);
      ByteArray label2 = new ByteArray(8);
      ThreadLabelOps.setLabel(h2, label2);
      clearRunq(s);

      // The regression itself: stale kill is CONTINUE, gen-2 untouched.
      int st = KillThreadOps.killThread(snd, h1, "stale-kill");
      check("reg.stale-kill-noop", st == Abi.CONTINUE, "st=" + st);
      check("reg.gen2-untouched",
          c2.raised == null && c2.pendingAsyncCount() == 0 && c2.holderPins == 0
              && snd.blockedOn == null && snd.state != FiberState.BLOCKED,
          "raised=" + c2.raised + " pins=" + c2.holderPins);

      // Frozen terminal observers never read the replacement generation.
      check("reg.status-terminal",
          ThreadOps.status(h1)[0] == ThreadOps.FINISHED && ThreadOps.status(h1)[1] == 0,
          "status=" + java.util.Arrays.toString(ThreadOps.status(h1)));
      check("reg.is-terminated", ThreadOps.isTerminated(h1) && !ThreadOps.isTerminated(h2),
          "terminated wrong");
      check("reg.label-terminal", ThreadLabelOps.label(h1) == label1
          && ThreadLabelOps.label(h2) == label2, "labels aliased");
      check("reg.setlabel-stale-refused",
          throwsWith(() -> ThreadLabelOps.setLabel(h1, label2),
              IllegalStateException.class, "ThreadLabelOps.setLabel: dead thread"),
          "stale setLabel accepted");
      if (FAST_MODE) {
        long before = c2.allocCounter.get();
        int rc = AllocationCounterOps.setOther(parent, 777L, h1);
        check("reg.alloc-stale-refused",
            rc != Abi.RETURN && c2.allocCounter.get() == before,
            "rc=" + rc + " counter moved");
      }

      // Eq/Ord reflect generations: holders never alias, order by id.
      check("reg.eq-generations",
          !h1.equals(h2) && !h2.equals(h1) && h1.equals(h1) && h2.equals(h2), "eq aliased");
      check("reg.ord-generations",
          h1.compareTo(h2) < 0 && h2.compareTo(h1) > 0 && h1.compareTo(h1) == 0, "ord wrong");
      Fiber probe = new Fiber(Abi.DEFAULT_FUEL, 64, false);
      Object t = new Object();
      Object u = new Object();
      boolean eqFast = ThreadObserveOps.threadIdEq(probe, tidBox(h1), tidBox(h2), t, u);
      check("reg.observe-eq", eqFast && probe.r[0] == t, "observe eq aliased");
      boolean neFast = ThreadObserveOps.threadIdNe(probe, tidBox(h1), tidBox(h2), t, u);
      check("reg.observe-ne", neFast && probe.r[0] == u, "observe ne wrong");
      boolean ltFast = ThreadObserveOps.threadIdLt(probe, tidBox(h1), tidBox(h2), t, u);
      check("reg.observe-lt", ltFast && probe.r[0] == u, "observe lt wrong");
      check("reg.cmp-thread", ThreadObserveOps.cmpThread(h1, h2) < 0
          && ThreadObserveOps.cmpThread(h2, h1) > 0
          && ThreadObserveOps.cmpThread(h1, h1) == 0, "cmpThread wrong");
      check("reg.elem-generations",
          !h1.equals(forgedLow) && ThreadObserveOps.cmpThread(forgedLow, h1) == 0,
          "forged duplicate aliased");

      // Negative: lower-id forged holder still refuses (never no-ops).
      check("neg.forged-lower-id-refused",
          throwsWith(() -> KillThreadOps.killThread(snd, forgedLow, "forged"),
              IllegalStateException.class, "killThread#: non-canonical ThreadId# holder"),
          "lower-id forged accepted");
      check("neg.forged-lower-id-pristine",
          c2.raised == null && c2.holderPins == 0, "forged kill touched gen2");

      killForRecycle(s, c2);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok threadid-lifetime-regression");
  }

  // --------------------------------------------------------------- positive

  /** Genuine current-generation kills still deliver; dead current-gen no-ops. */
  private static void genuineKillsStillDeliver() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      Fiber snd = sender(s);
      clearRunq(s);

      // Genuine live self-kill arms the raise at once.
      Fiber live = s.forkConfigured(parent, BOOT_INFO, box("live"), 0, false);
      ThreadId liveTid = live.threadId;
      clearRunq(s);
      Object payload = "genuine-kill";
      int st = KillThreadOps.killThread(live, liveTid, payload);
      check("pos.genuine-self-kill",
          st == Abi.RAISE && live.raised != null && live.raised.payload() == payload
              && live.holderPins == 0,
          "st=" + st + " raised=" + live.raised);
      live.raised = null;
      live.deliveringAsync = false;
      killForRecycle(s, live);

      // Dead but never recycled (still canonical): pinned no-op success.
      Fiber dead = s.forkConfigured(parent, BOOT_INFO, box("dead"), 0, false);
      ThreadId deadTid = dead.threadId;
      clearRunq(s);
      synchronized (RtsLock.LOCK) {
        dead.state = FiberState.DONE;
      }
      int dst = KillThreadOps.killThread(snd, deadTid, "dead-kill");
      check("pos.dead-current-noop",
          dst == Abi.CONTINUE && dead.holderPins == 0 && snd.blockedOn == null,
          "st=" + dst);

      // Alloc-counter positive on the live generation still resolves.
      Fiber live2 = s.forkConfigured(parent, BOOT_INFO, box("live2"), 0, false);
      ThreadId live2Tid = live2.threadId;
      clearRunq(s);
      int rc = AllocationCounterOps.setOther(parent, 4242L, tidBox(live2Tid));
      // setOther resolves the carrier directly (not a boxed constructor):
      // use the holder itself for the resolving assertion.
      int rc2 = AllocationCounterOps.setOther(parent, 4242L, live2Tid);
      check("pos.alloc-live-resolves",
          rc2 == Abi.RETURN && live2.allocCounter.get() == 4242L,
          "rc=" + rc + "/" + rc2 + " counter=" + live2.allocCounter.get());
      killForRecycle(s, live2);

      // Blocked cross-fiber kill: the scoped pin ends with the dispatch
      // return (never transferred to the parked sender), so pins read 0
      // immediately after BLOCK while the sender stays parked.
      Fiber masked = s.forkConfigured(parent, BOOT_INFO, box("masked"), 0, false);
      ThreadId maskedTid = masked.threadId;
      clearRunq(s);
      synchronized (RtsLock.LOCK) {
        masked.mask = Abi.MASKED_UNINTERRUPTIBLE;
      }
      int bst = KillThreadOps.killThread(snd, maskedTid, "blocked-kill");
      check("pos.blocked-pin-scoped",
          bst == Abi.BLOCK && masked.holderPins == 0 && snd.blockedOn != null,
          "st=" + bst + " pins=" + masked.holderPins + " blockedOn=" + snd.blockedOn);
      killForRecycle(s, masked);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok threadid-lifetime-positive");
  }

  // --------------------------------------------------------------- negative

  /** Forged same-id duplicates, malformed and stripped holders refuse. */
  private static void forgedAndMalformedRefuse() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      Fiber snd = sender(s);
      clearRunq(s);

      Fiber live = s.forkConfigured(parent, BOOT_INFO, box("live"), 0, false);
      ThreadId liveTid = live.threadId;
      clearRunq(s);

      ThreadId sameIdForged = forge(live);
      check("neg.same-id-forged-refused",
          throwsWith(() -> KillThreadOps.killThread(snd, sameIdForged, "forged"),
              IllegalStateException.class, "killThread#: non-canonical ThreadId# holder"),
          "same-id forged accepted");
      check("neg.same-id-pristine",
          live.raised == null && live.holderPins == 0 && !sameIdForged.equals(liveTid),
          "forged kill touched live fiber");

      // Malformed holder via ordinary reflection forge (no Unsafe): a
      // forged duplicate whose fiber field is reflectively nulled. The
      // kill must refuse it as an unknown thread, never no-op.
      ThreadId malformed = forge(live);
      Field fiberField = ThreadId.class.getDeclaredField("fiber");
      fiberField.setAccessible(true);
      fiberField.set(malformed, null);
      check("neg.malformed-refused",
          throwsWith(() -> KillThreadOps.killThread(snd, malformed, "bad"),
              IllegalArgumentException.class, "killThread#: unknown thread ("),
          "malformed holder accepted");

      // Construction-time malformed case: the private constructor refuses
      // an unassigned fiber (wrapped by reflective invocation).
      boolean unassignedRefused = false;
      try {
        forge(new Fiber(Abi.DEFAULT_FUEL, 64, false));
      } catch (java.lang.reflect.InvocationTargetException e) {
        unassignedRefused = e.getCause() instanceof IllegalArgumentException;
      }
      check("neg.unassigned-forge-refused", unassignedRefused, "unassigned forge accepted");

      // Thrown dispatch path: missing sender continuation refuses and the
      // scoped pin is still released (finally), leaving no pin behind.
      Fiber noCont = s.newFiber(0);
      check("neg.missing-cont-pin-released",
          throwsWith(() -> KillThreadOps.killThread(noCont, liveTid, "x"),
              IllegalStateException.class, "killThread#: sender continuation missing")
              && live.holderPins == 0 && live.raised == null,
          "thrown dispatch leaked a pin");

      // Stripped holder: authentic object, memo dropped, scheduler detached.
      Fiber stripped = s.forkConfigured(parent, BOOT_INFO, box("stripped"), 0, false);
      ThreadId strippedTid = stripped.threadId;
      clearRunq(s);
      stripped.threadId = null;
      stripped.scheduler = null;
      check("neg.stripped-refused",
          throwsWith(() -> KillThreadOps.killThread(snd, strippedTid, "bad"),
              IllegalArgumentException.class, "killThread#: unknown thread ("),
          "stripped holder accepted");
      check("neg.all-pristine",
          live.raised == null && live.holderPins == 0 && stripped.holderPins == 0,
          "refusals left pins/raises");

      killForRecycle(s, live);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok threadid-lifetime-negative");
  }

  // ------------------------------------------------------- posted generation

  // A cancelled sender can park again before its first message reaches
  // the owner. The record components can all be identical across reuse.
  private static void replacementWait(boolean repeatPayload) throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      Fiber snd = sender(s);
      clearRunq(s);
      Fiber first = s.forkConfigured(parent, BOOT_INFO, box("one"), 0, false);
      clearRunq(s);
      HsException ex = new HsException(HsException.USER, "first");
      MessageThrowTo old = new MessageThrowTo(first, snd, ex, true);
      AsyncReq revoked = new AsyncReq(9911L, ex, "first", snd);
      revoked.targetGeneration = first.threadId;
      putPosted(s, old, revoked);
      check("cancel before owner apply", revoked.claimRevoked(), "failed to revoke the initial wait");
      killForRecycle(s, first);
      Fiber next = s.forkConfigured(parent, BOOT_INFO, box("two"), 0, false);
      clearRunq(s);
      check("reused shell", first == next, "test did not exercise checkout");
      HsException nextEx = repeatPayload ? ex : new HsException(HsException.USER, "second");
      MessageThrowTo current = new MessageThrowTo(next, snd, nextEx, true);
      AsyncReq request = new AsyncReq(9912L, nextEx, "second", snd);
      request.targetGeneration = next.threadId;
      putPosted(s, current, request);
      ThrowToBlocker wait = new ThrowToBlocker(s, current, request, false);
      ThrowToBlocker.arrangePark(snd, wait);
      Object token = snd.waitToken;
      check("two pending messages", s.throwToPendingSnapshot().size() == 2,
          "equal messages lost a lifetime stamp");
      applyPosted(s, old);
      check("old post preserves replacement wait",
          snd.blockedOn == wait && snd.waitToken == token && snd.state == FiberState.BLOCKED
              && next.raised == null && next.pendingAsyncCount() == 0,
          "old delivery reached the new occupant or acknowledged the replacement wait");
      applyPosted(s, current);
      check("new post raises and acknowledges once",
          next.raised == nextEx && snd.blockedOn == null && snd.waitToken == null
              && s.throwToPendingSnapshot().isEmpty(),
          "new delivery lost or sender still parked");
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
  }

  @SuppressWarnings("unchecked")
  private static void putPosted(Scheduler s, MessageThrowTo msg, AsyncReq req) throws Exception {
    Field f = Scheduler.class.getDeclaredField("throwToRequests");
    f.setAccessible(true);
    ((java.util.Map<MessageThrowTo, AsyncReq>) f.get(s)).put(msg, req);
  }

  private static void applyPosted(Scheduler s, MessageThrowTo msg) throws Exception {
    Method m = Scheduler.class.getDeclaredMethod("applyThrowToMessage", MessageThrowTo.class);
    m.setAccessible(true);
    m.invoke(s, msg);
  }

  /**
   * A throwTo posted (and generation-stamped) for gen-1 must never deliver
   * into gen-2 after the shell is recycled; the same stamp on the current
   * generation still delivers. Regression for the posted-message crossing
   * window (map removal vs. owner apply vs. checkout).
   */
  private static void postedMessageCannotCrossRecycle() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      Fiber snd = sender(s);
      clearRunq(s);

      Fiber c1 = s.forkConfigured(parent, BOOT_INFO, box("gen1"), 0, false);
      ThreadId h1 = c1.threadId;
      clearRunq(s);
      HsException staleEx = new HsException(HsException.USER, "posted-stale");
      MessageThrowTo staleMsg = new MessageThrowTo(c1, snd, staleEx, true);
      AsyncReq staleReq = new AsyncReq(9901L, staleEx, "test", snd);
      staleReq.targetGeneration = h1;
      putPosted(s, staleMsg, staleReq);
      killForRecycle(s, c1);

      Fiber c2 = s.forkConfigured(parent, BOOT_INFO, box("gen2"), 0, false);
      if (FAST_MODE) {
        check("pos.posted-same-shell", c2 == c1, "checkout did not reuse the shell");
      }
      clearRunq(s);
      applyPosted(s, staleMsg);
      check("pos.posted-stale-dropped",
          c2.raised == null && c2.pendingAsyncCount() == 0 && snd.blockedOn == null,
          "stale posted message crossed into gen2: raised=" + c2.raised);
      killForRecycle(s, c2);

      Fiber c3 = s.forkConfigured(parent, BOOT_INFO, box("gen3"), 0, false);
      clearRunq(s);
      HsException liveEx = new HsException(HsException.USER, "posted-current");
      MessageThrowTo liveMsg = new MessageThrowTo(c3, snd, liveEx, true);
      AsyncReq liveReq = new AsyncReq(9902L, liveEx, "test", snd);
      liveReq.targetGeneration = c3.threadId;
      putPosted(s, liveMsg, liveReq);
      applyPosted(s, liveMsg);
      check("pos.posted-current-delivers",
          c3.raised != null && "posted-current".equals(c3.raised.payload()),
          "current-generation posted message lost: raised=" + c3.raised);
      c3.raised = null;
      c3.deliveringAsync = false;
      killForRecycle(s, c3);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok threadid-posted-generation");
  }

  // -------------------------------------------------------------- concurrent

  /**
   * Concurrent interleavings: workers fork/recycle children while stale
   * kills race checkouts on shared shells. Every stale kill must be a
   * CONTINUE no-op; no worker may throw or strand a pin observable at the
   * end (a shell checked out live legitimately ends with pins 0).
   */
  private static void concurrentRecycleAndStaleKill() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);
      List<String> violations = Collections.synchronizedList(new ArrayList<>());
      List<ThreadId> retained = Collections.synchronizedList(new ArrayList<>());
      int workers = 4;
      int iters = 60;
      // Pre-create per-worker senders on the main thread (newFiber is not
      // raced here); workers only race forkConfigured/kill/recycle.
      Fiber[] senders = new Fiber[workers];
      for (int w = 0; w < workers; w++) {
        senders[w] = sender(s);
      }
      clearRunq(s);
      List<Thread> threads = new ArrayList<>();
      for (int w = 0; w < workers; w++) {
        final int wid = w;
        final Fiber snd = senders[wid];
        Thread th =
            new Thread(
                () -> {
                  try {
                    for (int i = 0; i < iters; i++) {
                      Fiber child =
                          s.forkConfigured(parent, BOOT_INFO, box("w" + wid + "-" + i), 0, false);
                      ThreadId h = child.threadId;
                      if (h == null || h.fiber != child || h.id != child.id) {
                        violations.add("bad minted holder w=" + wid + " i=" + i);
                        continue;
                      }
                      retained.add(h);
                      if ((i & 3) == 0) {
                        Object payload = "self-" + wid + "-" + i;
                        int st = KillThreadOps.killThread(child, h, payload);
                        if (st != Abi.RAISE || child.raised == null
                            || child.raised.payload() != payload) {
                          violations.add("self-kill wrong w=" + wid + " i=" + i + " st=" + st);
                        }
                        child.raised = null;
                        child.deliveringAsync = false;
                      }
                      killForRecycle(s, child);
                      int st = KillThreadOps.killThread(snd, h, "stale");
                      if (st != Abi.CONTINUE) {
                        violations.add("stale kill not noop w=" + wid + " i=" + i + " st=" + st);
                      }
                    }
                  } catch (Throwable t) {
                    violations.add("worker threw w=" + wid + ": " + t);
                  }
                });
        threads.add(th);
        th.start();
      }
      for (Thread th : threads) {
        th.join(60000);
      }
      boolean joined = true;
      for (Thread th : threads) {
        joined &= !th.isAlive();
      }
      check("conc.joined", joined, "worker hung");
      check("conc.no-violations", violations.isEmpty(), violations.toString());
      check("conc.retained-count", retained.size() == workers * iters,
          "retained=" + retained.size());
      clearRunq(s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok threadid-lifetime-concurrent");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.out.println("usage: ThreadIdLifetimeCheck takes no arguments");
      System.exit(2);
    }
    staleHolderAfterRealRecycle();
    genuineKillsStillDeliver();
    forgedAndMalformedRefuse();
    postedMessageCannotCrossRecycle();
    replacementWait(false);
    replacementWait(true);
    concurrentRecycleAndStaleKill();
    if (failures != 0) {
      System.out.println("ThreadIdLifetimeCheck FAILED: " + failures + "/" + checks);
      System.exit(1);
    }
    System.out.println("ThreadIdLifetimeCheck PASS (" + checks + " checks)");
  }
}
