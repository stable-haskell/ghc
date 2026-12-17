// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Iterator;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

/**
 * ThreadId holder check/use atomicity triad (INV-QUAL-007; See Note
 * [ThreadId Holder Check/Use Atomicity] in {@link ThreadLabelOps}).
 *
 * <p>Regression leg (failing-first on the pre-fix unlocked checks): with
 * the test thread holding {@link RtsLock#LOCK} — the lock retirement and
 * carrier checkout run under — a worker performing a holder
 * check-then-use must not complete. Pre-fix, the unlocked {@code retired}
 * verdict let the worker read or write fiber state inside the window
 * where a recycle could interleave and alias the replacement generation;
 * post-fix the worker blocks on the lock until the section completes.
 * The completed-while-held observation is deterministic: the holder
 * monitor is held continuously by the test thread while polling.
 *
 * <p>Positive leg: live-generation operations still work, authentic-
 * retired reads serve the frozen terminal snapshot (including
 * {@code terminalAllocCounter}) after real carrier recycling, and a
 * clone send pins the holder (declining pooling) until delivery.
 *
 * <p>Negative leg: forged unauthentic-retired holders (claimed retirement
 * outside the fiber watermark) and malformed holders refuse fail-closed
 * on every consumer; stale-generation mutators refuse without touching
 * the replacement.
 *
 * <p>Mode-aware like {@code ThreadIdLifetimeCheck}: shell reuse (and
 * therefore authentic retirement) only happens in fast mode
 * ({@code -Dghcjvm.fastRuntime=true} / {@code allowUserFfi}); lock-held,
 * live-generation, and forged/malformed legs hold in both modes.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test> ghcjvm.rts.ThreadIdHolderAtomicityCheck}
 */
public final class ThreadIdHolderAtomicityCheck {
  private ThreadIdHolderAtomicityCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Scheduler.isFastRuntime();

  private static final Info SNAPSHOT_INFO =
      Info.constructor(
          "ghc-internal:GHC.Internal.Stack.CloneStack.StackSnapshot",
          1,
          new byte[] {Abi.REP_REF});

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
      return f.fault("entered during holder-atomicity check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info BOOT_INFO =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "holder-boot", 0, 1, 0, 0, 0);
  private static final Info BOX_INFO =
      Info.constructor("HolderAtomicityCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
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

  private static boolean throwsWith(
      Runnable r, Class<? extends Throwable> type, String messagePrefix) {
    try {
      r.run();
      return false;
    } catch (Throwable t) {
      String message = t.getMessage();
      return type.isInstance(t)
          && (message == null ? messagePrefix.isEmpty() : message.startsWith(messagePrefix));
    }
  }

  // ------------------------------------------------- lock-held regression

  private static final class HeldRun {
    boolean completedWhileHeld;
    Throwable error;
    boolean joined;
  }

  /**
   * Poll while the test thread continuously holds {@link RtsLock#LOCK}:
   * true when the worker finished inside the held window (the pre-fix
   * race), false once the worker is observed blocked on the monitor.
   */
  private static boolean completedWhileLockHeld(Thread worker, AtomicBoolean done)
      throws Exception {
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (System.nanoTime() < deadline) {
      if (done.get()) {
        return true;
      }
      if (worker.getState() == Thread.State.BLOCKED) {
        return false;
      }
      Thread.sleep(1L);
    }
    return done.get();
  }

  /** Run {@code r} on a worker while this thread holds {@link RtsLock#LOCK}. */
  private static HeldRun runWhileLockHeld(Runnable r) throws Exception {
    AtomicBoolean done = new AtomicBoolean();
    AtomicReference<Throwable> err = new AtomicReference<>();
    Thread worker =
        new Thread(
            () -> {
              try {
                r.run();
              } catch (Throwable t) {
                err.set(t);
              } finally {
                done.set(true);
              }
            });
    worker.setDaemon(true);
    HeldRun out = new HeldRun();
    synchronized (RtsLock.LOCK) {
      worker.start();
      out.completedWhileHeld = completedWhileLockHeld(worker, done);
    }
    worker.join(10_000L);
    out.error = err.get();
    out.joined = !worker.isAlive();
    return out;
  }

  private static void checkHeld(String name, HeldRun run) {
    check(
        name,
        !run.completedWhileHeld && run.joined && run.error == null,
        "completedWhileHeld=" + run.completedWhileHeld + " joined=" + run.joined
            + " error=" + run.error);
  }

  private static Fiber freshChild(Scheduler s, Fiber parent, String tag) {
    Fiber child = s.forkConfigured(parent, BOOT_INFO, box(tag), 0, false);
    clearRunq(s);
    return child;
  }

  /**
   * Regression legs: while {@link RtsLock#LOCK} is held (so no retirement
   * or checkout can interleave), every holder check/use must block rather
   * than complete against live fiber state. After release, each operation
   * linearizes on the still-live generation (retirement is driven only
   * after the worker joins), so live-generation results are exact.
   */
  private static void lockHeldRegression() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);

      // label read.
      {
        Fiber c1 = freshChild(s, parent, "label-read");
        ThreadId h1 = c1.threadId;
        ByteArray label1 = new ByteArray(8);
        ThreadLabelOps.setLabel(h1, label1);
        AtomicReference<ByteArray> result = new AtomicReference<>();
        HeldRun run = runWhileLockHeld(() -> result.set(ThreadLabelOps.label(h1)));
        checkHeld("reg.label-read-held", run);
        check("reg.label-read-live", result.get() == label1, "result=" + result.get());
        killForRecycle(s, c1);
      }

      // status read.
      {
        Fiber c1 = freshChild(s, parent, "status-read");
        ThreadId h1 = c1.threadId;
        AtomicReference<int[]> result = new AtomicReference<>();
        HeldRun run = runWhileLockHeld(() -> result.set(ThreadOps.status(h1)));
        checkHeld("reg.status-read-held", run);
        int[] triple = result.get();
        check(
            "reg.status-read-live",
            triple != null && triple[0] == ThreadOps.NOT_BLOCKED && triple[1] == 0,
            "triple=" + java.util.Arrays.toString(triple));
        killForRecycle(s, c1);
      }

      // setLabel write.
      {
        Fiber c1 = freshChild(s, parent, "setlabel-write");
        ThreadId h1 = c1.threadId;
        ByteArray labelX = new ByteArray(8);
        HeldRun run = runWhileLockHeld(() -> ThreadLabelOps.setLabel(h1, labelX));
        checkHeld("reg.setlabel-held", run);
        check("reg.setlabel-live", c1.label == labelX, "label=" + c1.label);
        killForRecycle(s, c1);
        Fiber gen2 = freshChild(s, parent, "setlabel-gen2");
        check("reg.setlabel-gen2-clean", gen2.label == null, "gen2 label=" + gen2.label);
        killForRecycle(s, gen2);
      }

      // readOther.
      {
        Fiber c1 = freshChild(s, parent, "readother");
        ThreadId h1 = c1.threadId;
        c1.allocCounter.set(4242L);
        AtomicReference<Long> result = new AtomicReference<>();
        HeldRun run =
            runWhileLockHeld(() -> result.set(AllocationCounterOps.readOther(parent, h1)));
        checkHeld("reg.readother-held", run);
        check("reg.readother-live", Long.valueOf(4242L).equals(result.get()),
            "result=" + result.get());
        killForRecycle(s, c1);
      }

      // setOther write.
      {
        Fiber c1 = freshChild(s, parent, "setother-write");
        ThreadId h1 = c1.threadId;
        AtomicReference<Integer> result = new AtomicReference<>();
        HeldRun run =
            runWhileLockHeld(
                () -> result.set(AllocationCounterOps.setOther(parent, 777L, h1)));
        checkHeld("reg.setother-held", run);
        check(
            "reg.setother-live",
            Integer.valueOf(Abi.RETURN).equals(result.get()) && c1.allocCounter.get() == 777L,
            "rc=" + result.get() + " counter=" + c1.allocCounter.get());
        killForRecycle(s, c1);
        Fiber gen2 = freshChild(s, parent, "setother-gen2");
        check(
            "reg.setother-gen2-clean",
            gen2.allocCounter.get() == 0L,
            "gen2 counter=" + gen2.allocCounter.get());
        killForRecycle(s, gen2);
      }

      // Allocation-limit enable toggle.
      {
        Fiber c1 = freshChild(s, parent, "limit-write");
        ThreadId h1 = c1.threadId;
        HeldRun run =
            runWhileLockHeld(
                () ->
                    MallocOps.invokeForeign(
                        "rts_enableThreadAllocationLimit",
                        "unlifted->void",
                        new Object[] {h1}));
        checkHeld("reg.limit-held", run);
        check("reg.limit-live", c1.allocLimitEnabled, "flag=" + c1.allocLimitEnabled);
        MallocOps.invokeForeign(
            "rts_disableThreadAllocationLimit", "unlifted->void", new Object[] {h1});
        check("pos.limit-disable", !c1.allocLimitEnabled, "flag=" + c1.allocLimitEnabled);
        killForRecycle(s, c1);
        Fiber gen2 = freshChild(s, parent, "limit-gen2");
        check(
            "reg.limit-gen2-clean",
            !gen2.allocLimitEnabled,
            "gen2 flag=" + gen2.allocLimitEnabled);
        killForRecycle(s, gen2);
      }

      // Overflow report size read (one fd-2 line is expected output).
      {
        Fiber c1 = freshChild(s, parent, "overflow-read");
        ThreadId h1 = c1.threadId;
        HeldRun run =
            runWhileLockHeld(() -> StackOverflowReportOps.reportOverflow(parent, h1));
        checkHeld("reg.overflow-held", run);
        killForRecycle(s, c1);
      }
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok holder-atomicity-regression");
  }

  // --------------------------------------------------------------- positive

  /** Extract and remove the posted clone request from cap 0's inbox. */
  private static StackClone.CloneRequest drainCloneRequest(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      Iterator<Message> it = s.caps.get(0).inbox.iterator();
      while (it.hasNext()) {
        Message msg = it.next();
        if (msg instanceof MessageWakeup w
            && w.token() instanceof StackClone.CloneRequest req) {
          it.remove();
          return req;
        }
      }
      return null;
    }
  }

  /**
   * Positive legs: (1) clone send pins the holder so pooling declines
   * until delivery releases the pin; (2) after real recycling, stale
   * reads serve the frozen terminal snapshot — allocation counter
   * included — while live-generation operations keep working.
   */
  private static void positiveLegs() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);

      // Clone pin leg. Own unbound scheduler: no carrier thread can drain
      // the inbox (and release the pin) before the assertions observe it.
      {
        Scheduler cs = new Scheduler(1);
        try {
          Fiber cparent = cs.newFiber(0);
          clearRunq(cs);
          Fiber c1 = freshChild(cs, cparent, "clone-pin");
          ThreadId h1 = c1.threadId;
          MVar mv = new MVar();
          Object ptr = StablePtrOps.make(mv);
          HeldRun run =
              runWhileLockHeld(
                  () -> StackClone.sendCloneStackMessage(h1, ptr, SNAPSHOT_INFO));
          checkHeld("pos.clone-send-held", run);
          check("pos.clone-pin-taken", c1.holderPins == 1, "pins=" + c1.holderPins);
          killForRecycle(cs, c1);
          if (FAST_MODE) {
            check("pos.clone-pin-declines-pooling", !h1.retired, "holder retired under pin");
          }
          StackClone.CloneRequest req = drainCloneRequest(cs);
          check("pos.clone-request-posted", req != null && req.mvar() == mv, "req=" + req);
          if (req != null) {
            StackClone.deliverClone(c1, req);
          }
          check("pos.clone-pin-released", c1.holderPins == 0, "pins=" + c1.holderPins);
          cs.maybeRecycleCarrier(c1);
          if (FAST_MODE) {
            check("pos.clone-retires-after-delivery", h1.retired, "holder not retired");
          }
        } finally {
          cs.shutdown();
        }
      }

      // Terminal-snapshot leg after real recycling.
      {
        Fiber c1 = freshChild(s, parent, "terminal-gen1");
        ThreadId h1 = c1.threadId;
        ByteArray label1 = new ByteArray(8);
        ThreadLabelOps.setLabel(h1, label1);
        c1.allocCounter.set(4242L);
        killForRecycle(s, c1);

        Fiber c2 = freshChild(s, parent, "terminal-gen2");
        ThreadId h2 = c2.threadId;
        ByteArray label2 = new ByteArray(8);
        ThreadLabelOps.setLabel(h2, label2);
        c2.capabilityLocked = true;
        int rc = AllocationCounterOps.setOther(parent, 99L, h2);
        check("pos.gen2-counter-set", rc == Abi.RETURN && c2.allocCounter.get() == 99L,
            "rc=" + rc);

        if (FAST_MODE) {
          check(
              "pos.readother-terminal",
              AllocationCounterOps.readOther(parent, h1) == 4242L,
              "readOther(h1)=" + AllocationCounterOps.readOther(parent, h1));
          int[] t1 = ThreadOps.status(h1);
          int[] t2 = ThreadOps.status(h2);
          check(
              "pos.status-terminal",
              t1[0] == ThreadOps.FINISHED && t1[2] == 0 && t2[2] == 1,
              "t1=" + java.util.Arrays.toString(t1) + " t2=" + java.util.Arrays.toString(t2));
          check(
              "pos.label-terminal",
              ThreadLabelOps.label(h1) == label1 && ThreadLabelOps.label(h2) == label2,
              "labels aliased");
          check("pos.is-terminated", ThreadOps.isTerminated(h1) && !ThreadOps.isTerminated(h2),
              "terminated wrong");
        }

        // Live-generation read still resolves after recycling.
        check(
            "pos.readother-live-after-recycle",
            AllocationCounterOps.readOther(parent, h2) == 99L,
            "readOther(h2)=" + AllocationCounterOps.readOther(parent, h2));
        killForRecycle(s, c2);
      }
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok holder-atomicity-positive");
  }

  // --------------------------------------------------------------- negative

  private static ThreadId duplicate(Fiber fiber) throws ReflectiveOperationException {
    var constructor = ThreadId.class.getDeclaredConstructor(Fiber.class);
    constructor.setAccessible(true);
    return constructor.newInstance(fiber);
  }

  // Same id and plausible terminal fields, but no retirement by the scheduler.
  private static ThreadId forgeUnauthenticRetired(Fiber f, ByteArray label) throws Exception {
    ThreadId forged = duplicate(f);
    forged.terminalStatus = 777;
    forged.terminalCap = 777;
    forged.terminalLocked = true;
    forged.terminalLabel = label;
    forged.terminalAllocCounter = 555L;
    forged.terminalStackBytes = 666L;
    forged.retired = true;
    return forged;
  }

  /**
   * Negative legs: unauthentic-retired and malformed holders refuse
   * fail-closed on every consumer (no sentinel leakage, no live-fiber
   * touch); authentic-stale mutators refuse without touching the
   * replacement generation.
   */
  private static void negativeLegs() throws Exception {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);

      Fiber c1 = freshChild(s, parent, "neg-gen1");
      ThreadId h1 = c1.threadId;
      ByteArray label1 = new ByteArray(8);
      ThreadLabelOps.setLabel(h1, label1);
      c1.allocCounter.set(4242L);
      killForRecycle(s, c1);
      Fiber c2 = freshChild(s, parent, "neg-gen2");
      ThreadId h2 = c2.threadId;
      ByteArray label2 = new ByteArray(8);
      ThreadLabelOps.setLabel(h2, label2);
      c2.allocCounter.set(99L);

      // Unauthentic-retired forged holder naming the (possibly recycled) shell.
      ThreadId forged = forgeUnauthenticRetired(c2, label1);
      check(
          "neg.forged-status-refused",
          throwsWith(
              () -> ThreadOps.status(forged),
              IllegalStateException.class,
              "ThreadOps: retired"),
          "forged status accepted");
      check(
          "neg.forged-isterminated-refused",
          throwsWith(
              () -> ThreadOps.isTerminated(forged),
              IllegalStateException.class,
              "ThreadOps: retired"),
          "forged isTerminated accepted");
      check(
          "neg.forged-label-refused",
          throwsWith(
              () -> ThreadLabelOps.label(forged),
              IllegalStateException.class,
              "ThreadLabelOps.label: retired"),
          "forged label accepted");
      check(
          "neg.forged-readother-refused",
          throwsWith(
              () -> AllocationCounterOps.readOther(parent, forged),
              IllegalStateException.class,
              "REFUSED: allocation-counter read"),
          "forged readOther accepted");
      Fiber probe = s.newFiber(0);
      clearRunq(s);
      int rc = AllocationCounterOps.setOther(probe, 31337L, forged);
      check(
          "neg.forged-setother-refused",
          rc != Abi.RETURN && c2.allocCounter.get() == 99L,
          "rc=" + rc + " counter=" + c2.allocCounter.get());
      check(
          "neg.forged-setlabel-refused",
          throwsWith(
              () -> ThreadLabelOps.setLabel(forged, label1),
              IllegalStateException.class,
              "ThreadLabelOps.setLabel: dead thread"),
          "forged setLabel accepted");
      check(
          "neg.forged-limit-refused",
          throwsWith(
              () ->
                  MallocOps.invokeForeign(
                      "rts_enableThreadAllocationLimit",
                      "unlifted->void",
                      new Object[] {forged}),
              IllegalStateException.class,
              "REFUSED: rts_enableThreadAllocationLimit"),
          "forged limit toggle accepted");
      check("neg.forged-pristine", !c2.allocLimitEnabled && c2.label == label2,
          "forged ops touched gen2");
      MVar mv = new MVar();
      Object ptr = StablePtrOps.make(mv);
      check(
          "neg.forged-clone-refused",
          throwsWith(
              () -> StackClone.sendCloneStackMessage(forged, ptr, SNAPSHOT_INFO),
              IllegalStateException.class,
              "REFUSED: stg_sendCloneStackMessagezh"),
          "forged clone accepted");
      check(
          "neg.forged-overflow-refused",
          throwsWith(
              () -> StackOverflowReportOps.reportOverflow(parent, forged),
              IllegalStateException.class,
              "StackOverflowReportOps: retired"),
          "forged overflow accepted");
      check("neg.forged-no-pin", c2.holderPins == 0, "pins=" + c2.holderPins);

      // Malformed holder with a missing fiber.
      ThreadId malformed = duplicate(c2);
      Field target = ThreadId.class.getDeclaredField("fiber");
      target.setAccessible(true);
      target.set(malformed, null);
      check(
          "neg.malformed-status-refused",
          throwsWith(
              () -> ThreadOps.status(malformed),
              NullPointerException.class,
              "ThreadOps.status fiber"),
          "malformed status accepted");
      check(
          "neg.malformed-label-refused",
          throwsWith(
              () -> ThreadLabelOps.label(malformed),
              NullPointerException.class,
              "ThreadLabelOps.label fiber"),
          "malformed label accepted");
      check(
          "neg.malformed-readother-refused",
          throwsWith(
              () -> AllocationCounterOps.readOther(parent, malformed),
              IllegalStateException.class,
              "REFUSED: allocation-counter read"),
          "malformed readOther accepted");
      check(
          "neg.malformed-clone-refused",
          throwsWith(
              () -> StackClone.sendCloneStackMessage(malformed, ptr, SNAPSHOT_INFO),
              IllegalStateException.class,
              "REFUSED: stg_sendCloneStackMessagezh"),
          "malformed clone accepted");
      check(
          "neg.malformed-overflow-refused",
          throwsWith(
              () -> StackOverflowReportOps.reportOverflow(parent, malformed),
              NullPointerException.class,
              ""),
          "malformed overflow accepted");

      // Authentic-stale mutators refuse without touching the replacement.
      if (FAST_MODE) {
        check(
            "neg.stale-setlabel-refused",
            throwsWith(
                () -> ThreadLabelOps.setLabel(h1, label2),
                IllegalStateException.class,
                "ThreadLabelOps.setLabel: dead thread"),
            "stale setLabel accepted");
        Fiber probe2 = s.newFiber(0);
        clearRunq(s);
        int src = AllocationCounterOps.setOther(probe2, 777L, h1);
        check(
            "neg.stale-setother-refused",
            src != Abi.RETURN && c2.allocCounter.get() == 99L,
            "rc=" + src + " counter=" + c2.allocCounter.get());
        check(
            "neg.stale-limit-refused",
            throwsWith(
                () ->
                    MallocOps.invokeForeign(
                        "rts_enableThreadAllocationLimit",
                        "unlifted->void",
                        new Object[] {h1}),
                IllegalStateException.class,
                "REFUSED: rts_enableThreadAllocationLimit"),
            "stale limit toggle accepted");
        check(
            "neg.stale-clone-refused",
            throwsWith(
                () -> StackClone.sendCloneStackMessage(h1, ptr, SNAPSHOT_INFO),
                IllegalStateException.class,
                "REFUSED: stg_sendCloneStackMessagezh"),
            "stale clone accepted");
        check(
            "neg.stale-gen2-pristine",
            c2.label == label2 && c2.allocCounter.get() == 99L && !c2.allocLimitEnabled
                && c2.holderPins == 0,
            "stale mutators touched gen2");
      }
      check("neg.live-holder-live", !ThreadOps.isTerminated(h2), "live holder terminated");
      killForRecycle(s, c2);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok holder-atomicity-negative");
  }

  // -------------------------------------------------------------- concurrent

  /**
   * Concurrent interleavings (fast mode): workers hammer every stale-
   * holder consumer while the main thread cycles death/recycle of new
   * generations on the same shell pool. Every stale read must serve the
   * frozen gen-1 snapshot, every stale mutator must refuse, and the
   * current generation's counter/label/flag must never move.
   */
  private static void concurrentStaleConsumers() throws Exception {
    if (!FAST_MODE) {
      System.out.println("ok holder-atomicity-concurrent (skipped: non-fast mode)");
      return;
    }
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);
      Fiber c1 = freshChild(s, parent, "conc-gen1");
      ThreadId h1 = c1.threadId;
      ByteArray label1 = new ByteArray(8);
      ThreadLabelOps.setLabel(h1, label1);
      c1.allocCounter.set(4242L);
      killForRecycle(s, c1);
      Fiber gen = freshChild(s, parent, "conc-gen2");
      ByteArray genLabel = new ByteArray(8);
      ThreadLabelOps.setLabel(gen.threadId, genLabel);
      gen.allocCounter.set(1000L);
      AtomicReference<Fiber> currentGen = new AtomicReference<>(gen);
      AtomicReference<ByteArray> currentLabel = new AtomicReference<>(genLabel);
      AtomicReference<Long> currentCounter = new AtomicReference<>(1000L);

      List<String> violations = Collections.synchronizedList(new ArrayList<>());
      int workers = 4;
      int iters = 300;
      Fiber[] currents = new Fiber[workers];
      for (int w = 0; w < workers; w++) {
        currents[w] = s.newFiber(0);
      }
      clearRunq(s);
      final long terminalCounter = 4242L;
      List<Thread> threads = new ArrayList<>();
      for (int w = 0; w < workers; w++) {
        final int wid = w;
        final Fiber cur = currents[wid];
        Thread th =
            new Thread(
                () -> {
                  try {
                    for (int i = 0; i < iters; i++) {
                      long read = AllocationCounterOps.readOther(cur, h1);
                      if (read != terminalCounter) {
                        violations.add("readOther=" + read + " w=" + wid);
                      }
                      if (ThreadLabelOps.label(h1) != label1) {
                        violations.add("label aliased w=" + wid);
                      }
                      int[] triple = ThreadOps.status(h1);
                      if (triple[0] != ThreadOps.FINISHED || triple[2] != 0) {
                        violations.add(
                            "status=" + java.util.Arrays.toString(triple) + " w=" + wid);
                      }
                      try {
                        ThreadLabelOps.setLabel(h1, genLabel);
                        violations.add("setLabel accepted w=" + wid);
                      } catch (IllegalStateException expected) {
                        // Stale-generation mutator refusal.
                      }
                      int rc = AllocationCounterOps.setOther(cur, 777L, h1);
                      if (rc == Abi.RETURN) {
                        violations.add("setOther accepted w=" + wid);
                      }
                    }
                  } catch (Throwable t) {
                    violations.add("worker threw w=" + wid + ": " + t);
                  }
                });
        threads.add(th);
        th.start();
      }
      // Cycle generations on the main thread while workers hammer h1.
      for (int g = 3; g <= 5; g++) {
        Fiber prev = currentGen.get();
        killForRecycle(s, prev);
        Fiber next = freshChild(s, parent, "conc-gen" + g);
        ByteArray nextLabel = new ByteArray(8);
        ThreadLabelOps.setLabel(next.threadId, nextLabel);
        long value = 1000L + g;
        next.allocCounter.set(value);
        currentGen.set(next);
        currentLabel.set(nextLabel);
        currentCounter.set(value);
      }
      for (Thread th : threads) {
        th.join(60_000L);
      }
      boolean joined = true;
      for (Thread th : threads) {
        joined &= !th.isAlive();
      }
      check("conc.joined", joined, "worker hung");
      check("conc.no-violations", violations.isEmpty(), violations.toString());
      Fiber last = currentGen.get();
      check(
          "conc.current-gen-pristine",
          last.allocCounter.get() == currentCounter.get()
              && last.label == currentLabel.get()
              && !last.allocLimitEnabled
              && last.holderPins == 0,
          "counter=" + last.allocCounter.get() + " pins=" + last.holderPins);
      killForRecycle(s, last);
      clearRunq(s);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok holder-atomicity-concurrent");
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      System.out.println("usage: ThreadIdHolderAtomicityCheck takes no arguments");
      System.exit(2);
    }
    lockHeldRegression();
    positiveLegs();
    negativeLegs();
    concurrentStaleConsumers();
    if (failures != 0) {
      System.out.println("ThreadIdHolderAtomicityCheck FAILED: " + failures + "/" + checks);
      System.exit(1);
    }
    System.out.println("ThreadIdHolderAtomicityCheck PASS (" + checks + " checks)");
  }
}
