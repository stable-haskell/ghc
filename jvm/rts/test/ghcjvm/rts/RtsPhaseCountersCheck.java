// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Post-G/H phase attribution + default-off RTS counters (Astra plan item 1).
 *
 * <p>Pins the {@link RtsCounters} contract end to end, 100% pure in-process
 * Java, mode-aware like {@link SliceGThrowToRecycleCheck}: identical
 * functional verdicts with counters OFF (default) and ON
 * ({@code -Dghcjvm.rts.counters=true}), in default and fast
 * ({@code -Dghcjvm.fastRuntime=true} or {@code -Dghcjvm.allowUserFfi=true})
 * runtime modes.
 *
 * <p>Legs (INV-QUAL-007 triad inside one class):
 * regression — every leg pins exact pre-existing functional outcomes
 * (throwTo acks across direct/masked/queued/dead, sync inline transfer
 * depth, STM outcomes, carrier reuse, thunk claim pairing) so any behavior
 * change fails here first;
 * positive (+) — with counters ON each leg asserts exact deterministic
 * counter deltas (direct vs masked-slot vs queued slow-path vs dead,
 * park/wake pairing, carrier hit vs fresh alloc, handler transfer vs
 * Pap fallback, STM flat/general vs conflict/retry/abort/direct,
 * black-hole claim vs update-frame push);
 * negative (-) — null throwTo args refuse loudly with zero counter
 * movement, invalid fork masks refuse before any allocation, and the
 * empty-read-set retry aborts instead of parking.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.RtsPhaseCountersCheck}.
 */
public final class RtsPhaseCountersCheck {
  private RtsPhaseCountersCheck() {}

  private static int checks;
  private static int failures;

  private static final boolean FAST_MODE =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");
  private static final boolean COUNTERS = RtsCounters.ENABLED;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      checks++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  /** All-zero report (counters OFF shape): pinned for parity. */
  private static final String ALL_ZEROS =
      "{\"throwToDirect\":0,\"throwToMaskedSlot\":0,\"throwToSlowBlocked\":0,"
          + "\"throwToSlowDelivered\":0,\"throwToDead\":0,\"fiberPark\":0,\"fiberWake\":0,"
          + "\"carrierPoolHit\":0,\"carrierPoolMiss\":0,\"syncHandlerTransfer\":0,"
          + "\"syncPapFallback\":0,\"stmRootStarted\":0,\"stmFlatCommit\":0,"
          + "\"stmGeneralCommit\":0,\"stmConflictRetry\":0,\"stmRetryPark\":0,\"stmAbort\":0,"
          + "\"stmDirectCommit\":0,\"blackholeClaim\":0,\"updateFramePush\":0}";

  /** Read one counter from the deterministic report line. */
  private static long counterOf(String key) {
    String json = RtsCounters.reportJson();
    String needle = "\"" + key + "\":";
    int at = json.indexOf(needle);
    if (at < 0) {
      throw new AssertionError("missing counter " + key + " in " + json);
    }
    int s = at + needle.length();
    int e = s;
    while (e < json.length() && Character.isDigit(json.charAt(e))) {
      e++;
    }
    return Long.parseLong(json.substring(s, e));
  }

  private record Box(long v) {}

  private static HsException ex(String tag) {
    return new HsException(HsException.USER, new Box(tag.hashCode()));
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

  private static void clearRunq(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(cap).runq.clear();
    }
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during phase-counters check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info BOOT_INFO =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "pc-boot", 0, 1, 0, 0, 0);

  private static Con box(Object payload) {
    return new Con.R1(
        Info.constructor("RtsPhaseCountersCheck.Box", 1, new byte[] {Abi.REP_REF }), payload);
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

  // ---------------------------------------------------------- throwTo legs

  private static void throwToLeg() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      clearRunq(s, 0);
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      long masked0 = counterOf("throwToMaskedSlot");
      long queued0 = counterOf("throwToSlowBlocked");
      String ack = s.throwTo(sender, target, ex("pc-masked"));
      check("pc-throwto-masked-blocked", "blocked".equals(ack), "ack=" + ack);
      check("pc-throwto-masked-queued", sender.blockedOn instanceof ThrowToBlocker,
          "blockedOn=" + sender.blockedOn);
      if (COUNTERS) {
        if (FAST_MODE) {
          check("pc-count-masked-slot",
              counterOf("throwToMaskedSlot") - masked0 == 1
                  && counterOf("throwToSlowBlocked") - queued0 == 0,
              "slot=" + counterOf("throwToMaskedSlot") + " queued="
                  + counterOf("throwToSlowBlocked"));
        } else {
          check("pc-count-masked-slow",
              counterOf("throwToSlowBlocked") - queued0 == 1
                  && counterOf("throwToMaskedSlot") - masked0 == 0,
              "queued=" + counterOf("throwToSlowBlocked"));
        }
      } else {
        check("pc-off-masked-zero",
            counterOf("throwToMaskedSlot") == 0 && counterOf("throwToSlowBlocked") == 0,
            RtsCounters.reportJson());
      }
      // Escalation: the slot is live, so the second sender takes the exact
      // slow path (native LIFO: its deque entry drains first).
      Fiber sender2 = s.newFiber(0);
      clearRunq(s, 0);
      long queued1 = counterOf("throwToSlowBlocked");
      String ack2 = s.throwTo(sender2, target, ex("pc-second"));
      check("pc-throwto-escalated-blocked", "blocked".equals(ack2), "ack2=" + ack2);
      if (COUNTERS) {
        check("pc-count-escalated-slow", counterOf("throwToSlowBlocked") - queued1 == 1,
            "queued=" + counterOf("throwToSlowBlocked"));
      }
      // Unmasked idle target: direct delivery (fast) or slow-path delivery.
      Fiber idle = s.newFiber(0);
      Fiber sender3 = s.newFiber(0);
      clearRunq(s, 0);
      long direct0 = counterOf("throwToDirect");
      long slowD0 = counterOf("throwToSlowDelivered");
      String ack3 = s.throwTo(sender3, idle, ex("pc-direct"));
      check("pc-throwto-direct-delivered", "delivered".equals(ack3), "ack3=" + ack3);
      check("pc-throwto-direct-raised", idle.raised != null, "raised=" + idle.raised);
      if (COUNTERS) {
        if (FAST_MODE) {
          check("pc-count-direct",
              counterOf("throwToDirect") - direct0 == 1
                  && counterOf("throwToSlowDelivered") - slowD0 == 0,
              "direct=" + counterOf("throwToDirect"));
        } else {
          check("pc-count-direct-slow",
              counterOf("throwToSlowDelivered") - slowD0 == 1
                  && counterOf("throwToDirect") - direct0 == 0,
              "slowD=" + counterOf("throwToSlowDelivered"));
        }
      }
      // Dead target: the ack is "dead" with no delivery.
      synchronized (RtsLock.LOCK) {
        idle.state = FiberState.DONE;
      }
      idle.releaseDoneStorage();
      s.ackThrowers(idle, "dead");
      Fiber sender4 = s.newFiber(0);
      clearRunq(s, 0);
      long dead0 = counterOf("throwToDead");
      String ack4 = s.throwTo(sender4, idle, ex("pc-dead"));
      check("pc-throwto-dead", "dead".equals(ack4), "ack4=" + ack4);
      if (COUNTERS) {
        check("pc-count-dead", counterOf("throwToDead") - dead0 == 1,
            "dead=" + counterOf("throwToDead"));
      }
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok pc-throwto-leg");
  }

  // ------------------------------------------------------- park/wake leg

  private static final class StubBlocker implements Blocker {
    boolean linked;

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      linked = true;
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      linked = false;
      return CancelResult.REMOVED;
    }
  }

  private static final class ResumeCode extends Code {
    static final ResumeCode CODE = new ResumeCode();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<pc-resume>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("resume ran during phase-counters check");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  private static void parkWakeLeg() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber f = s.newFiber(0);
      clearRunq(s, 0);
      f.next = ResumeCode.FRAME;
      StubBlocker stub = new StubBlocker();
      WaitEdge edge = new WaitEdge(WaitEdge.Kind.MVAR, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          stub, f, f.id);
      long park0 = counterOf("fiberPark");
      long wake0 = counterOf("fiberWake");
      Object tok = Fiber.park(f, stub, edge);
      check("pc-park-token", tok == edge, "tok=" + tok);
      check("pc-park-blocked", f.state == FiberState.BLOCKED && f.waitToken == edge,
          "state=" + f.state);
      if (COUNTERS) {
        check("pc-count-park", counterOf("fiberPark") - park0 == 1,
            "park=" + counterOf("fiberPark"));
      } else {
        check("pc-off-park-zero", counterOf("fiberPark") == 0, RtsCounters.reportJson());
      }
      s.postToOwner(f, new MessageWakeup(f, edge));
      s.caps.get(0).drainInbox();
      check("pc-wake-ready", f.state == FiberState.READY && f.blockedOn == null,
          "state=" + f.state + " blockedOn=" + f.blockedOn);
      if (COUNTERS) {
        check("pc-count-wake", counterOf("fiberWake") - wake0 == 1,
            "wake=" + counterOf("fiberWake"));
      } else {
        check("pc-off-wake-zero", counterOf("fiberWake") == 0, RtsCounters.reportJson());
      }
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok pc-park-wake-leg");
  }

  // ------------------------------------------------- sync transfer leg

  private static final class PopOnly extends Code {
    static final PopOnly CODE = new PopOnly();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<pc-pop>", 0, 0, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      return f.fault("pop ran during phase-counters check");
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  private static Fiber standalone(int words) {
    return new Fiber(10_000, words, false);
  }

  private static void syncTransferLeg() {
    Fiber f = standalone(128);
    f.pushInfo(Stop.frame(0, 0));
    Object closure = new Box(7);
    if (!CatchFrame.pushCompiledWithPop(
        f, CatchFrame.standardTrampoline(), closure, Abi.MASKED_INTERRUPTIBLE, PopOnly.FRAME)) {
      throw new AssertionError("push failed: " + f.faultMessage());
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Object payload = new Box(8);
    f.raised = new HsException(HsException.USER, payload);
    int depth = f.stackDepthRefs();
    long t0 = counterOf("syncHandlerTransfer");
    int st = CatchFrame.tryUnwindSyncRaiseInline(f, PopOnly.FRAME, depth);
    if (FAST_MODE) {
      check("pc-sync-transfer", st == -1, "st=" + st);
      check("pc-sync-raised-clear",
          f.raised == null && f.r[0] == payload, "raised=" + f.raised + " r0=" + f.r[0]);
      check("pc-sync-stack", f.stackDepthRefs() == 1 && f.stackDepthWords() == 0,
          "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      if (COUNTERS) {
        check("pc-count-transfer", counterOf("syncHandlerTransfer") - t0 == 1,
            "transfer=" + counterOf("syncHandlerTransfer"));
      }
    } else {
      check("pc-sync-decline", st == Integer.MIN_VALUE, "st=" + st);
      check("pc-sync-untouched", f.raised != null, "raised cleared in default mode");
      if (COUNTERS) {
        check("pc-count-transfer-zero", counterOf("syncHandlerTransfer") - t0 == 0,
            "transfer=" + counterOf("syncHandlerTransfer"));
      } else {
        check("pc-off-transfer-zero", counterOf("syncHandlerTransfer") == 0,
            RtsCounters.reportJson());
      }
    }
    System.out.println("ok pc-sync-transfer-leg");
  }

  // ------------------------------------------------- Pap fallback leg

  private static final class HandlerEntry extends Code {
    static final HandlerEntry CODE = new HandlerEntry();
    static final Info ENTRY = Info.block(CODE, 0, Abi.FUNCTION, "pc-handler", 0, 1, 0, 0);
    int calls;
    Object seen;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      seen = f.r[0];
      f.r[0] = new Box(-1);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return ENTRY;
    }
  }

  private static void papFallbackLeg() {
    Fiber f = standalone(256);
    f.pushInfo(Stop.frame(0, 0));
    // Manual narrow lazy frame without the fused pop (same bottom-to-top
    // layout pushCompiledLazy2WithPop produces): packed word, captures,
    // handler entry, lazy Info on top for the unwind dispatch.
    if (!f.reserve(1, 4)) {
      throw new AssertionError("reserve failed: " + f.faultMessage());
    }
    f.pushW((Abi.UNMASKED & 0xFF) | (0 << 8));
    f.pushR(null);
    f.pushR(null);
    f.pushR(HandlerEntry.ENTRY);
    f.pushInfo(CatchFrame.compiledLazyFrame());
    f.mask = Abi.UNMASKED;
    Object payload = new Box(9);
    f.raised = new HsException(HsException.USER, payload);
    long p0 = counterOf("syncPapFallback");
    long t0 = counterOf("syncHandlerTransfer");
    int st = CatchFrame.compiledLazyFrame().code.unwind(f);
    if (FAST_MODE) {
      // Direct leg: the handler Pap is materialized, then applied.
      check("pc-pap-no-fault", st != Abi.FAULT, "st=" + st);
      check("pc-pap-raised-clear", f.raised == null, "raised=" + f.raised);
      if (COUNTERS) {
        check("pc-count-pap", counterOf("syncPapFallback") - p0 == 1,
            "pap=" + counterOf("syncPapFallback"));
        check("pc-count-pap-no-inline", counterOf("syncHandlerTransfer") - t0 == 0,
            "transfer=" + counterOf("syncHandlerTransfer"));
      }
    } else {
      // Pap-free install: captures plus the exception straight into the
      // reference bank, next = the handler entry, zero heap allocation.
      check("pc-papfree-continue", st == Abi.CONTINUE, "st=" + st);
      check("pc-papfree-next", f.next == HandlerEntry.ENTRY, "next=" + f.next);
      check("pc-papfree-raised-clear", f.raised == null, "raised=" + f.raised);
      if (COUNTERS) {
        check("pc-count-pap-zero", counterOf("syncPapFallback") - p0 == 0,
            "pap=" + counterOf("syncPapFallback"));
      } else {
        check("pc-off-pap-zero", counterOf("syncPapFallback") == 0, RtsCounters.reportJson());
      }
    }
    System.out.println("ok pc-pap-fallback-leg metric st=" + st);
  }

  // ---------------------------------------------------------- STM leg

  private static void stmLeg() {
    Fiber f = standalone(512);
    long started0 = counterOf("stmRootStarted");
    long flat0 = counterOf("stmFlatCommit");
    long general0 = counterOf("stmGeneralCommit");
    long conflict0 = counterOf("stmConflictRetry");
    long retry0 = counterOf("stmRetryPark");
    long abort0 = counterOf("stmAbort");
    // Flat commit: a single-TVar write.
    TVar tv1 = new TVar(new Box(1), StmTxn.NO_TRACE);
    StmTxn t1 = StmTxn.acquire(f, StmTxn.NO_TRACE);
    t1.write(tv1, new Box(2));
    check("pc-stm-flat", t1.finish(f, false) == StmTxn.Outcome.COMMITTED, "flat commit");
    // Abort: a stale read never publishes.
    TVar tv2 = new TVar(new Box(10), StmTxn.NO_TRACE);
    StmTxn ta = StmTxn.acquire(f, StmTxn.NO_TRACE);
    ta.read(tv2);
    StmTxn tb = StmTxn.acquire(f, StmTxn.NO_TRACE);
    tb.write(tv2, new Box(11));
    check("pc-stm-bump", tb.finish(f, false) == StmTxn.Outcome.COMMITTED, "bump commit");
    check("pc-stm-abort", ta.finish(f, false) == StmTxn.Outcome.ABORTED, "stale abort");
    // Conflict: a condemned root re-runs instead of committing.
    TVar tv3 = new TVar(new Box(20), StmTxn.NO_TRACE);
    StmTxn t = StmTxn.acquire(f, StmTxn.NO_TRACE);
    t.read(tv3);
    StmTxn tx = StmTxn.acquire(f, StmTxn.NO_TRACE);
    tx.write(tv3, new Box(21));
    check("pc-stm-bump2", tx.finish(f, false) == StmTxn.Outcome.COMMITTED, "bump2 commit");
    StmTxn c = t.beginOrElse();
    c.read(tv3);
    t.mergeChild(c);
    t.requestRetry();
    check("pc-stm-conflict", t.finish(f, true) == StmTxn.Outcome.CONFLICT, "condemned retry");
    // Retry park: a live read set parks on its watches.
    TVar tv4 = new TVar(new Box(30), StmTxn.NO_TRACE);
    StmTxn tr = StmTxn.acquire(f, StmTxn.NO_TRACE);
    tr.read(tv4);
    tr.requestRetry();
    check("pc-stm-retry", tr.finish(f, true) == StmTxn.Outcome.RETRY, "retry park");
    // Empty-read-set retry is a boundary abort, never a park.
    StmTxn te = StmTxn.acquire(f, StmTxn.NO_TRACE);
    te.requestRetry();
    check("pc-stm-empty-abort", te.finish(f, false) == StmTxn.Outcome.ABORTED, "empty abort");
    // General commit: a 9-TVar log spills past the inline budget.
    StmTxn tg = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (int i = 0; i < 9; i++) {
      tg.write(new TVar(new Box(100 + i), StmTxn.NO_TRACE), new Box(200 + i));
    }
    check("pc-stm-general", tg.finish(f, false) == StmTxn.Outcome.COMMITTED, "general commit");
    if (COUNTERS) {
      check("pc-count-stm-started", counterOf("stmRootStarted") - started0 == 8,
          "started=" + counterOf("stmRootStarted"));
      check("pc-count-stm-flat", counterOf("stmFlatCommit") - flat0 == 3,
          "flat=" + counterOf("stmFlatCommit"));
      check("pc-count-stm-general", counterOf("stmGeneralCommit") - general0 == 1,
          "general=" + counterOf("stmGeneralCommit"));
      check("pc-count-stm-conflict", counterOf("stmConflictRetry") - conflict0 == 1,
          "conflict=" + counterOf("stmConflictRetry"));
      check("pc-count-stm-retry", counterOf("stmRetryPark") - retry0 == 1,
          "retry=" + counterOf("stmRetryPark"));
      check("pc-count-stm-abort", counterOf("stmAbort") - abort0 == 2,
          "abort=" + counterOf("stmAbort"));
    } else {
      check("pc-off-stm-zero",
          counterOf("stmRootStarted") == 0 && counterOf("stmFlatCommit") == 0
              && counterOf("stmGeneralCommit") == 0 && counterOf("stmConflictRetry") == 0
              && counterOf("stmRetryPark") == 0 && counterOf("stmAbort") == 0,
          RtsCounters.reportJson());
    }
    System.out.println("ok pc-stm-leg");
  }

  // ------------------------------------------------- direct commit leg

  private static void directCommitLeg() {
    long started0 = counterOf("stmRootStarted");
    long flat0 = counterOf("stmFlatCommit");
    long direct0 = counterOf("stmDirectCommit");
    int wantInline = FAST_MODE ? Integer.MIN_VALUE : Abi.RETURN;
    // Standard frame: dispatcher-bypass commit through finishInline.
    Fiber f = standalone(512);
    TVar tv = new TVar(new Box(40), StmTxn.NO_TRACE);
    Object action = new Box(41);
    if (!AtomicallyFrame.push(f, action)) {
      throw new AssertionError("push failed: " + f.faultMessage());
    }
    f.currentTxn.write(tv, new Box(42));
    int st = AtomicallyFrame.finishInline(f, f.stackDepthRefs());
    check("pc-direct-inline", st == wantInline, "st=" + st + " want=" + wantInline);
    check("pc-direct-restored", f.currentTxn == null, "txn=" + f.currentTxn);
    // Lazy frame: dispatcher-bypass commit pops the frame unread (no Pap).
    Fiber g = standalone(512);
    TVar tvb = new TVar(new Box(50), StmTxn.NO_TRACE);
    if (!AtomicallyFrame.pushLazy2(g, HandlerEntry.ENTRY, null, null, 0, 2)) {
      throw new AssertionError("lazy push failed: " + g.faultMessage());
    }
    g.currentTxn.write(tvb, new Box(52));
    int st2 = AtomicallyFrame.finishInlineLazy2(g, g.stackDepthRefs());
    check("pc-direct-lazy", st2 == wantInline, "st2=" + st2 + " want=" + wantInline);
    check("pc-direct-lazy-restored", g.currentTxn == null, "txn=" + g.currentTxn);
    if (COUNTERS) {
      check("pc-count-direct-commit", counterOf("stmDirectCommit") - direct0 == 2,
          "direct=" + counterOf("stmDirectCommit"));
      check("pc-count-direct-started", counterOf("stmRootStarted") - started0 == 2,
          "started=" + counterOf("stmRootStarted"));
      check("pc-count-direct-flat", counterOf("stmFlatCommit") - flat0 == 2,
          "flat=" + counterOf("stmFlatCommit"));
    } else {
      check("pc-off-direct-zero",
          counterOf("stmDirectCommit") == 0 && counterOf("stmRootStarted") == 0
              && counterOf("stmFlatCommit") == 0,
          RtsCounters.reportJson());
    }
    check("pc-direct-value", tvRawValue(tv) instanceof Box, "value=" + tvRawValue(tv));
    check("pc-direct-lazy-value", tvRawValue(tvb) instanceof Box, "lazy=" + tvRawValue(tvb));
    System.out.println("ok pc-direct-commit-leg");
  }

  /**
   * Read back a TVar's committed value through test-only field introspection
   * (same package precedent as the slot-shape probes): no transaction, so the
   * attribution above stays exact. Single-threaded, post-commit, exact.
   */
  private static Object tvRawValue(TVar tv) {
    try {
      java.lang.reflect.Field fld = TVar.class.getDeclaredField("value");
      fld.setAccessible(true);
      return fld.get(tv);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError("tvar introspection failed", e);
    }
  }

  // ------------------------------------------------------ carrier leg

  private static void carrierLeg() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s, 0);
      long hit0 = counterOf("carrierPoolHit");
      long miss0 = counterOf("carrierPoolMiss");
      Fiber c1 = s.forkConfigured(parent, BOOT_INFO, box("pc-1"), 0, false);
      clearRunq(s, 0);
      check("pc-fork-fresh", c1 != null && c1 != parent, "c1=" + c1);
      if (COUNTERS) {
        check("pc-count-fork-miss", counterOf("carrierPoolMiss") - miss0 == 1
            && counterOf("carrierPoolHit") - hit0 == 0,
            "miss=" + counterOf("carrierPoolMiss") + " hit=" + counterOf("carrierPoolHit"));
      }
      killForRecycle(s, c1);
      Fiber c2 = s.forkConfigured(parent, BOOT_INFO, box("pc-2"), 0, false);
      clearRunq(s, 0);
      check("pc-fork-again", c2 != null, "c2=null");
      if (COUNTERS) {
        if (FAST_MODE) {
          check("pc-count-carrier-hit",
              counterOf("carrierPoolHit") - hit0 == 1
                  && counterOf("carrierPoolMiss") - miss0 == 1,
              "hit=" + counterOf("carrierPoolHit") + " miss=" + counterOf("carrierPoolMiss"));
        } else {
          check("pc-count-carrier-miss2",
              counterOf("carrierPoolMiss") - miss0 == 2
                  && counterOf("carrierPoolHit") - hit0 == 0,
              "miss=" + counterOf("carrierPoolMiss"));
        }
      } else {
        check("pc-off-carrier-zero",
            counterOf("carrierPoolHit") == 0 && counterOf("carrierPoolMiss") == 0,
            RtsCounters.reportJson());
      }
      killForRecycle(s, c2);
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok pc-carrier-leg");
  }

  // -------------------------------------------------------- thunk leg

  private static final class ThunkBody extends Code {
    static final ThunkBody CODE = new ThunkBody();
    static final Info ENTRY = Info.thunk(CODE, 0, "pc-thunk");

    @Override
    public int run(int label, Fiber f) {
      return f.fault("thunk body ran during phase-counters check");
    }

    @Override
    public Info info(int label) {
      return ENTRY;
    }
  }

  private static void thunkLeg() {
    long claim0 = counterOf("blackholeClaim");
    long push0 = counterOf("updateFramePush");
    // Enter path: claim plus update frame, paired.
    Fiber f = standalone(128);
    Thunk t = Thunk.of0(ThunkBody.ENTRY);
    int st = t.claimUnevaluated(f);
    check("pc-thunk-claim", st == Abi.CONTINUE, "st=" + st);
    check("pc-thunk-next", f.next == ThunkBody.ENTRY, "next=" + f.next);
    if (COUNTERS) {
      check("pc-count-claim", counterOf("blackholeClaim") - claim0 == 1,
          "claim=" + counterOf("blackholeClaim"));
      check("pc-count-update", counterOf("updateFramePush") - push0 == 1,
          "push=" + counterOf("updateFramePush"));
    }
    t.revertBlackhole();
    // PIC path: claim without any update frame.
    Fiber f2 = standalone(128);
    Thunk t2 = Thunk.of0(ThunkBody.ENTRY);
    check("pc-thunk-pic", t2.tryClaimUnevaluated(f2), "pic claim lost");
    if (COUNTERS) {
      check("pc-count-claim-pic", counterOf("blackholeClaim") - claim0 == 2,
          "claim=" + counterOf("blackholeClaim"));
      check("pc-count-update-pic", counterOf("updateFramePush") - push0 == 1,
          "push=" + counterOf("updateFramePush"));
    } else {
      check("pc-off-thunk-zero",
          counterOf("blackholeClaim") == 0 && counterOf("updateFramePush") == 0,
          RtsCounters.reportJson());
    }
    t2.revertBlackhole();
    System.out.println("ok pc-thunk-leg");
  }

  // ------------------------------------------------------ negative leg

  private static void negativeLeg() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s, 0);
      long direct0 = counterOf("throwToDirect");
      long dead0 = counterOf("throwToDead");
      long queued0 = counterOf("throwToSlowBlocked");
      boolean nullTarget = false;
      try {
        s.throwTo(sender, null, ex("pc-null"));
      } catch (NullPointerException expected) {
        nullTarget = true;
      }
      check("pc-neg-null-target", nullTarget, "accepted null target");
      boolean nullEx = false;
      try {
        s.throwTo(sender, target, null);
      } catch (NullPointerException expected) {
        nullEx = true;
      }
      check("pc-neg-null-ex", nullEx, "accepted null exception");
      // Failed deliveries move no counter (the outcome arms never ran).
      if (COUNTERS) {
        check("pc-neg-no-count",
            counterOf("throwToDirect") - direct0 == 0
                && counterOf("throwToDead") - dead0 == 0
                && counterOf("throwToSlowBlocked") - queued0 == 0,
            RtsCounters.reportJson());
      }
      // An illegal fork mask refuses before any checkout or allocation.
      Fiber parent = s.newFiber(0);
      clearRunq(s, 0);
      long miss0 = counterOf("carrierPoolMiss");
      long hit0 = counterOf("carrierPoolHit");
      parent.mask = 99;
      boolean badMask = false;
      try {
        s.forkConfigured(parent, BOOT_INFO, box("pc-bad"), 0, false);
      } catch (IllegalArgumentException expected) {
        badMask = true;
      }
      check("pc-neg-bad-mask", badMask, "accepted mask 99");
      if (COUNTERS) {
        check("pc-neg-no-alloc",
            counterOf("carrierPoolMiss") - miss0 == 0
                && counterOf("carrierPoolHit") - hit0 == 0,
            "miss=" + counterOf("carrierPoolMiss"));
      }
    } finally {
      unbindQuietly(s);
      s.shutdown();
    }
    System.out.println("ok pc-negative-leg");
  }

  public static void main(String[] args) {
    System.out.println("mode fast=" + FAST_MODE + " counters=" + COUNTERS);
    // Single reset: every leg asserts before/after deltas, and the closing
    // report line carries the exact cumulative totals (no per-leg resets).
    RtsCounters.resetForTest();
    throwToLeg();
    parkWakeLeg();
    syncTransferLeg();
    papFallbackLeg();
    stmLeg();
    directCommitLeg();
    carrierLeg();
    thunkLeg();
    negativeLeg();
    if (!COUNTERS) {
      check("pc-off-zeros", RtsCounters.reportJson().equals(ALL_ZEROS),
          RtsCounters.reportJson());
    }
    // Shutdown emission: when ghcjvm.startup.trace points at a file, this
    // appends the image_exit record plus (counters ON only) the additive
    // rts_counters record. Unconfigured (the normal check runs): no-op.
    StartupTimings.finish(0);
    RtsCounters.printNow();
    System.out.println("rts-phase-counters " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
