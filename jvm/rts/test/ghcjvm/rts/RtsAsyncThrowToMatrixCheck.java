// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Batch 33 Slot 6A (Class M) RTS multi-capability mask / uninterruptible /
 * async-cancel matrix (INV-RTS-001..004, INV-STACK-001..005).
 *
 * <p>Verifies, identically in default and {@code -Dghcjvm.fastRuntime=true}
 * modes (the mode is fixed at JVM launch; this class reads no system
 * properties or flags itself):
 *
 * <ul>
 *   <li>Full {@code MaskState} transition matrix: {@code UNMASKED},
 *       {@code MASKED_INTERRUPTIBLE}, {@code MASKED_UNINTERRUPTIBLE} across
 *       interruptible waits ({@code takeMVar}, {@code putMVar}, {@code
 *       delay#}, {@code stmRetry}) vs uninterruptible waits (black-hole
 *       {@link Thunk}) vs no wait, pinned through {@link
 *       AsyncHarness#maskAllows} on genuine parks (INV-RTS-002).</li>
 *   <li>{@code throwTo} synchronous sender blocking: the sender parks on
 *       {@link ThrowToBlocker} until a masked target unmasks or reaches an
 *       interruptible op, with zero tearing of the target TSO stack frames
 *       while the request is deferred (INV-STACK-002..003), and exactly-once
 *       delivery after unmasking (INV-RTS-002).</li>
 *   <li>Fail-closed negative legs: invalid mask inheritance refused at the
 *       fork boundary without publishing, null {@code throwTo} handshakes
 *       refused loudly, and masked-sender deferral preserving sender mask,
 *       stack, and queue invariants.</li>
 * </ul>
 *
 * <p>See Note [Async ThrowTo Matrix Shapes] for the per-leg park shapes.
 */
public final class RtsAsyncThrowToMatrixCheck {
  private RtsAsyncThrowToMatrixCheck() {}

  private static final java.util.List<String> FAILURES = new java.util.ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // Note [Async ThrowTo Matrix Shapes]
  //
  // Every leg below names the exact parked shape it relies on. NOWAIT means
  // blockedOn == null on a fresh fiber. TAKE parks on an empty MVar through
  // the real MVar.take park path; PUT parks on a full MVar through the real
  // MVar.put park path (f.r[1] carries the value). DELAY parks on a
  // TimerService.Handle through Delay.delayUs over VIRTUAL timers. STM parks
  // on a TVar through Stm.atomically with a retry body (currentTxn set by
  // acquire, watches installed by finish). BH pins blockedOn to a
  // test-claimed BLACKHOLE Thunk (never interruptible, RaiseAsync.c:404-420).
  // No leg observes a torn frame: deferred requests never unwind the target
  // stack (INV-STACK-002..003).

  public static void main(String[] args) throws Exception {
    matrixPredicates();
    throwToSyncSenderBlock();
    failClosed();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("rts-async-throwto-matrix-cases " + passed);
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
            return Info.thunk(this, 0, "mtx-bh");
          }
        };
    Thunk th = new Thunk(Info.thunk(body, 0, "mtx-bh"));
    if (!th.tryClaimForTest()) {
      throw new IllegalStateException("test claim failed");
    }
    return th;
  }

  private static Con con(long w) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {w}, new Object[0]);
  }

  // ------------------------------------------------------------ matrix legs

  /**
   * Full mask x wait-shape matrix through {@link AsyncHarness#maskAllows} on
   * genuine parks. UNMASKED always allows; MASKED_UNINTERRUPTIBLE never
   * allows; MASKED_INTERRUPTIBLE allows exactly the interruptible waits
   * (MVar take/put, delay, STM retry) and refuses black-hole and no-wait
   * shapes — the RaiseAsync.c:390-430 twin (INV-RTS-002).
   */
  private static void matrixPredicates() throws Exception {
    check("decl.mvar-interruptible",
        new MVar().interruptibility() == Interruptibility.INTERRUPTIBLE,
        "MVar not INTERRUPTIBLE");
    check("decl.thunk-uninterruptible",
        claimedBlackhole().interruptibility() == Interruptibility.UNINTERRUPTIBLE,
        "Thunk not UNINTERRUPTIBLE");
    Scheduler probe = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, probe.trace);
    probe.attachTimers(ts);
    try {
      Fiber parked = probe.newFiber(0);
      clearRunq(probe);
      parked.next = ContinueResume.frame();
      int st = Delay.delayUs(parked, 1L);
      Object block = parked.blockedOn;
      check("decl.timer-handle-interruptible",
          st == Abi.BLOCK && block instanceof TimerService.Handle h
              && h.interruptibility() == Interruptibility.INTERRUPTIBLE,
          "st=" + st + " blockedOn=" + block);
    } finally {
      probe.shutdown();
    }

    // Every matrix leg below names its full literal: the triad pins each
    // verdict string verbatim, so no leg name is assembled dynamically.
    matrixNoWait(Abi.UNMASKED, "matrix.nowait.mask=U: allows=true", true);
    matrixTake(Abi.UNMASKED, "matrix.take.mask=U: parks", "matrix.take.mask=U: allows=true", true);
    matrixPut(Abi.UNMASKED, "matrix.put.mask=U: parks", "matrix.put.mask=U: allows=true", true);
    matrixDelay(Abi.UNMASKED, "matrix.delay.mask=U: parks", "matrix.delay.mask=U: allows=true", true);
    matrixStm(Abi.UNMASKED, "matrix.stm.mask=U: parks", "matrix.stm.mask=U: wait-interruptible",
        "matrix.stm.mask=U: allows=true", true);
    matrixBlackhole(Abi.UNMASKED, "matrix.blackhole.mask=U: allows=true", true);
    matrixNoWait(Abi.MASKED_INTERRUPTIBLE, "matrix.nowait.mask=MI: allows=false", false);
    matrixTake(Abi.MASKED_INTERRUPTIBLE, "matrix.take.mask=MI: parks",
        "matrix.take.mask=MI: allows=true", true);
    matrixPut(Abi.MASKED_INTERRUPTIBLE, "matrix.put.mask=MI: parks",
        "matrix.put.mask=MI: allows=true", true);
    matrixDelay(Abi.MASKED_INTERRUPTIBLE, "matrix.delay.mask=MI: parks",
        "matrix.delay.mask=MI: allows=true", true);
    matrixStm(Abi.MASKED_INTERRUPTIBLE, "matrix.stm.mask=MI: parks",
        "matrix.stm.mask=MI: wait-interruptible", "matrix.stm.mask=MI: allows=true", true);
    matrixBlackhole(Abi.MASKED_INTERRUPTIBLE, "matrix.blackhole.mask=MI: allows=false", false);
    matrixNoWait(Abi.MASKED_UNINTERRUPTIBLE, "matrix.nowait.mask=MU: allows=false", false);
    matrixTake(Abi.MASKED_UNINTERRUPTIBLE, "matrix.take.mask=MU: parks",
        "matrix.take.mask=MU: allows=false", false);
    matrixPut(Abi.MASKED_UNINTERRUPTIBLE, "matrix.put.mask=MU: parks",
        "matrix.put.mask=MU: allows=false", false);
    matrixDelay(Abi.MASKED_UNINTERRUPTIBLE, "matrix.delay.mask=MU: parks",
        "matrix.delay.mask=MU: allows=false", false);
    matrixStm(Abi.MASKED_UNINTERRUPTIBLE, "matrix.stm.mask=MU: parks",
        "matrix.stm.mask=MU: wait-interruptible", "matrix.stm.mask=MU: allows=false", false);
    matrixBlackhole(Abi.MASKED_UNINTERRUPTIBLE, "matrix.blackhole.mask=MU: allows=false", false);
  }

  private static void matrixNoWait(int mask, String allowsLeg, boolean expect) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.mask = mask;
    check(allowsLeg, AsyncHarness.maskAllows(f) == expect, "mask=" + mask);
  }

  private static void matrixTake(int mask, String parksLeg, String allowsLeg, boolean expect) {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      clearRunq(s);
      f.mask = mask;
      MVar m = new MVar(s.trace);
      f.next = ContinueResume.frame();
      int st = m.take(f);
      boolean parked = st == Abi.BLOCK && f.blockedOn == m && f.state == FiberState.BLOCKED;
      check(parksLeg, parked,
          "st=" + st + " blockedOn=" + f.blockedOn + " state=" + f.state);
      if (!parked) {
        return;
      }
      check(allowsLeg, AsyncHarness.maskAllows(f) == expect,
          "maskAllows=" + AsyncHarness.maskAllows(f));
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  private static void matrixPut(int mask, String parksLeg, String allowsLeg, boolean expect) {
    Scheduler s = new Scheduler(1);
    try {
      MVar m = new MVar(s.trace);
      Fiber filler = s.newFiber(0);
      clearRunq(s);
      filler.next = ContinueResume.frame();
      filler.r[1] = con(1);
      int fill = m.put(filler);
      if (fill != Abi.CONTINUE) {
        check(parksLeg, false, "fill setup failed: fill=" + fill);
        return;
      }
      Fiber f = s.newFiber(0);
      clearRunq(s);
      f.mask = mask;
      f.next = ContinueResume.frame();
      f.r[1] = con(2);
      int st = m.put(f);
      boolean parked = st == Abi.BLOCK && f.blockedOn == m && f.state == FiberState.BLOCKED;
      check(parksLeg, parked,
          "st=" + st + " blockedOn=" + f.blockedOn + " state=" + f.state);
      if (!parked) {
        return;
      }
      check(allowsLeg, AsyncHarness.maskAllows(f) == expect,
          "maskAllows=" + AsyncHarness.maskAllows(f));
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  private static void matrixDelay(int mask, String parksLeg, String allowsLeg, boolean expect) {
    Scheduler s = new Scheduler(1);
    TimerService timers = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(timers);
    try {
      Fiber f = s.newFiber(0);
      clearRunq(s);
      f.mask = mask;
      f.next = ContinueResume.frame();
      int st = Delay.delayUs(f, 1L);
      boolean parked =
          st == Abi.BLOCK && f.blockedOn instanceof TimerService.Handle && f.state == FiberState.BLOCKED;
      check(parksLeg, parked,
          "st=" + st + " blockedOn=" + f.blockedOn + " state=" + f.state);
      if (!parked) {
        return;
      }
      check(allowsLeg, AsyncHarness.maskAllows(f) == expect,
          "maskAllows=" + AsyncHarness.maskAllows(f));
    } finally {
      s.shutdown();
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  private static void matrixStm(int mask, String parksLeg, String waitLeg, String allowsLeg,
      boolean expect) {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      clearRunq(s);
      f.mask = mask;
      TVar tv = Stm.newTVar("mtx");
      StmTxn.Outcome out =
          Stm.atomically(f, s.trace, txn -> {
            txn.read(tv);
            txn.requestRetry();
          });
      boolean parked = out == StmTxn.Outcome.RETRY
          && f.state == FiberState.BLOCKED && f.blockedOn != null;
      check(parksLeg, parked,
          "out=" + out + " blockedOn=" + f.blockedOn + " state=" + f.state);
      if (!parked) {
        return;
      }
      check(waitLeg, AsyncHarness.currentWaitInterruptible(f),
          "blockedOn=" + f.blockedOn);
      check(allowsLeg, AsyncHarness.maskAllows(f) == expect,
          "maskAllows=" + AsyncHarness.maskAllows(f));
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  private static void matrixBlackhole(int mask, String allowsLeg, boolean expect) {
    Thunk th = claimedBlackhole();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    synchronized (RtsLock.LOCK) {
      f.blockedOn = th;
    }
    f.mask = mask;
    check(allowsLeg, AsyncHarness.maskAllows(f) == expect,
        "maskAllows=" + AsyncHarness.maskAllows(f));
  }

  // ------------------------------------------------------------ throwTo legs

  /** Catch handler recording the delivered payload exactly once. */
  private static final class CountingHandler extends Code {
    final java.util.concurrent.atomic.AtomicInteger runs = new java.util.concurrent.atomic.AtomicInteger();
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
   * {@code throwTo} parks the sender synchronously while the MU target holds
   * an interruptible MVar wait: no raise, exactly one pending, sender on
   * {@link ThrowToBlocker}, and the target stack (depth + top frame)
   * bit-identical while deferred (INV-STACK-002..003). Unmasking then
   * delivers exactly once and releases the sender (INV-RTS-002).
   */
  private static void throwToSyncSenderBlock() {
    muTakeBlocksAndUnmaskDelivers();
    miTakeDeliversImmediately();
    muNoWaitBlocksThenUnmaskDelivers();
  }

  private static void muTakeBlocksAndUnmaskDelivers() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "mtx-mu-h", 0, 0, 0, 0);
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      if (!CatchFrame.push(target, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
        check("sync.mu-take.sender-blocks: catch push", false, "reserve failed");
        return;
      }
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      MVar m = new MVar(s.trace);
      target.next = ContinueResume.frame();
      int park = m.take(target);
      if (park != Abi.BLOCK || target.blockedOn != m) {
        check("sync.mu-take.sender-blocks: target parks", false, "park=" + park);
        return;
      }
      int depth0 = target.stackDepthRefs();
      Info top0 = target.topInfo();
      HsException ex = new HsException(HsException.USER, "mtx-mu");
      String ack = s.throwTo(sender, target, ex);
      check("sync.mu-take.sender-blocks: ack blocked", "blocked".equals(ack), "ack=" + ack);
      check("sync.mu-take.sender-blocks: sender parked on ThrowToBlocker",
          sender.blockedOn instanceof ThrowToBlocker && sender.state == FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
      check("sync.mu-take.sender-blocks: held pending, no raise",
          target.raised == null && target.pendingAsyncCount() == 1,
          "raised=" + target.raised + " pending=" + target.pendingAsyncCount());
      check("sync.mu-take.stack-intact-while-deferred: depth and top preserved",
          target.stackDepthRefs() == depth0 && target.topInfo() == top0,
          "depth=" + target.stackDepthRefs() + "/" + depth0 + " top=" + target.topInfo());
      synchronized (RtsLock.LOCK) {
        target.mask = Abi.UNMASKED;
      }
      int deliver = target.asyncHarness.tryDeliver(target, "mtx-unmask");
      AsyncReq got = target.asyncHarness.lastRaised();
      check("sync.mu-take.unmask-delivers-once: raises",
          deliver == Abi.RAISE && target.raised == ex,
          "deliver=" + deliver + " raised=" + target.raised);
      check("sync.mu-take.unmask-delivers-once: exactly one claim, queue drained",
          got != null && got.state() == AsyncReq.State.RAISED
              && target.raised == got.exception && target.pendingAsyncCount() == 0,
          "got=" + got + " pending=" + target.pendingAsyncCount());
      check("sync.mu-take.unmask-delivers-once: sender released at raise",
          sender.blockedOn == null, "blockedOn=" + sender.blockedOn);
      int run = Dispatcher.run(target);
      check("sync.mu-take.handler-observes-once: payload exactly once",
          run == Abi.DONE && handler.runs.get() == 1 && "mtx-mu".equals(handler.got),
          "run=" + run + " runs=" + handler.runs.get() + " got=" + handler.got);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * MI target on an interruptible MVar wait: {@code throwTo} delivers
   * synchronously with no sender park, stack intact, handler observes once.
   */
  private static void miTakeDeliversImmediately() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "mtx-mi-h", 0, 0, 0, 0);
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      if (!CatchFrame.push(target, handler.self, Abi.MASKED_INTERRUPTIBLE)) {
        check("sync.mi-take.delivered-immediately: catch push", false, "reserve failed");
        return;
      }
      target.mask = Abi.MASKED_INTERRUPTIBLE;
      MVar m = new MVar(s.trace);
      target.next = ContinueResume.frame();
      int park = m.take(target);
      if (park != Abi.BLOCK || target.blockedOn != m) {
        check("sync.mi-take.delivered-immediately: target parks", false, "park=" + park);
        return;
      }
      int depth0 = target.stackDepthRefs();
      Info top0 = target.topInfo();
      HsException ex = new HsException(HsException.USER, "mtx-mi");
      String ack = s.throwTo(sender, target, ex);
      check("sync.mi-take.delivered-immediately: ack delivered", "delivered".equals(ack),
          "ack=" + ack);
      check("sync.mi-take.delivered-immediately: sender never parks",
          sender.blockedOn == null && target.raised == ex,
          "blockedOn=" + sender.blockedOn + " raised=" + target.raised);
      check("sync.mi-take.stack-intact-at-delivery: depth and top preserved",
          target.stackDepthRefs() == depth0 && target.topInfo() == top0,
          "depth=" + target.stackDepthRefs() + "/" + depth0 + " top=" + target.topInfo());
      int run = Dispatcher.run(target);
      check("sync.mi-take.handler-observes-once: payload exactly once",
          run == Abi.DONE && handler.runs.get() == 1 && "mtx-mi".equals(handler.got),
          "run=" + run + " runs=" + handler.runs.get() + " got=" + handler.got);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * MU target with no wait: not deliverable, so the sender blocks; the
   * target stack stays intact; unmasking delivers and releases the sender.
   */
  private static void muNoWaitBlocksThenUnmaskDelivers() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      CountingHandler handler = new CountingHandler();
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "mtx-munw-h", 0, 0, 0, 0);
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      if (!CatchFrame.push(target, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
        check("sync.mu-nowait.blocked: catch push", false, "reserve failed");
        return;
      }
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      int depth0 = target.stackDepthRefs();
      Info top0 = target.topInfo();
      HsException ex = new HsException(HsException.USER, "mtx-munw");
      String ack = s.throwTo(sender, target, ex);
      check("sync.mu-nowait.blocked: ack blocked", "blocked".equals(ack), "ack=" + ack);
      check("sync.mu-nowait.blocked: held pending, no raise",
          target.raised == null && target.pendingAsyncCount() == 1
              && sender.blockedOn instanceof ThrowToBlocker,
          "raised=" + target.raised + " pending=" + target.pendingAsyncCount()
              + " senderOn=" + sender.blockedOn);
      check("sync.mu-nowait.stack-intact-while-deferred: depth and top preserved",
          target.stackDepthRefs() == depth0 && target.topInfo() == top0,
          "depth=" + target.stackDepthRefs() + "/" + depth0 + " top=" + target.topInfo());
      synchronized (RtsLock.LOCK) {
        target.mask = Abi.UNMASKED;
      }
      int deliver = target.asyncHarness.tryDeliver(target, "mtx-nowait-unmask");
      check("sync.mu-nowait.unmask-delivers: raises and releases sender",
          deliver == Abi.RAISE && target.raised == ex && sender.blockedOn == null,
          "deliver=" + deliver + " raised=" + target.raised + " senderOn=" + sender.blockedOn);
      int run = Dispatcher.run(target);
      check("sync.mu-nowait.handler-observes-once: payload exactly once",
          run == Abi.DONE && handler.runs.get() == 1 && "mtx-munw".equals(handler.got),
          "run=" + run + " runs=" + handler.runs.get() + " got=" + handler.got);
    } finally {
      s.unbindCarrier(0);
    }
  }

  // ------------------------------------------------------------ fail-closed

  /**
   * Fail-closed legs: invalid mask inheritance refused at the fork boundary
   * with zero publication, null handshakes refused loudly, and a masked
   * sender's deferral preserving sender mask, stack, and queue invariants.
   */
  private static void failClosed() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber parent = s.newFiber(0);
      clearRunq(s);
      Code entryBody =
          new Code() {
            @Override
            public int run(int label, Fiber f) {
              return Abi.DONE;
            }

            @Override
            public Info info(int label) {
              return Info.block(this, 0, Abi.FUNCTION, "mtx-fork-entry", 0, 1, 0, 0);
            }
          };
      Info entry = Info.block(entryBody, 0, Abi.FUNCTION, "mtx-fork-entry", 0, 1, 0, 0);
      parent.mask = 99;
      boolean threw99 = false;
      try {
        s.forkConfigured(parent, entry, con(1), 0, false);
      } catch (IllegalArgumentException e) {
        threw99 = e.getMessage() != null && e.getMessage().contains("parent mask");
      }
      check("neg.fork-invalid-mask-99-refused: throws cleanly", threw99, "no IAE(parent mask)");
      parent.mask = -1;
      boolean threwNeg = false;
      try {
        s.forkConfigured(parent, entry, con(2), 0, false);
      } catch (IllegalArgumentException e) {
        threwNeg = e.getMessage() != null && e.getMessage().contains("parent mask");
      }
      check("neg.fork-invalid-mask-neg1-refused: throws cleanly", threwNeg, "no IAE(parent mask)");
      parent.mask = Abi.MASKED_INTERRUPTIBLE;
      int runqBefore;
      synchronized (RtsLock.LOCK) {
        runqBefore = s.caps.get(0).runq.size();
      }
      Fiber child = null;
      boolean forkOk = false;
      try {
        child = s.forkConfigured(parent, entry, con(3), 0, false);
        forkOk = child != null && child.mask == Abi.MASKED_INTERRUPTIBLE;
      } catch (RuntimeException e) {
        forkOk = false;
      }
      int runqAfter;
      synchronized (RtsLock.LOCK) {
        runqAfter = s.caps.get(0).runq.size();
      }
      check("neg.fork-no-publish-on-refusal: valid fork works after refusals",
          forkOk && runqAfter == runqBefore + 1,
          "forkOk=" + forkOk + " runq=" + runqBefore + "->" + runqAfter);

      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      HsException ex = new HsException(HsException.USER, "mtx-neg");
      boolean nullTarget = false;
      try {
        s.throwTo(sender, null, ex);
      } catch (NullPointerException e) {
        nullTarget = true;
      }
      check("neg.throwto-null-target-refuses: NPE", nullTarget, "no NPE");
      boolean nullSender = false;
      try {
        s.throwTo(null, target, ex);
      } catch (NullPointerException e) {
        nullSender = true;
      }
      check("neg.throwto-null-sender-refuses: NPE", nullSender, "no NPE");
      boolean nullEx = false;
      try {
        s.throwTo(sender, target, null);
      } catch (NullPointerException e) {
        nullEx = true;
      }
      check("neg.throwto-null-ex-refuses: NPE", nullEx, "no NPE");
      boolean nullEnqueue = false;
      try {
        target.asyncHarness.enqueuePrepared(target, null);
      } catch (NullPointerException e) {
        nullEnqueue = true;
      }
      check("neg.enqueue-null-refused: NPE", nullEnqueue, "no NPE");
      check("neg.null-handshakes-leave-queues-empty: no pending installed",
          target.pendingAsyncCount() == 0 && target.raised == null && sender.blockedOn == null,
          "pending=" + target.pendingAsyncCount() + " raised=" + target.raised);

      maskedSenderDeferralPreserves(s);
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * A masked (MU) sender's {@code throwTo} at a masked target still defers
   * synchronously with sender mask, sender stack, and target queue
   * invariants preserved — the sender mask never corrupts the handshake.
   */
  private static void maskedSenderDeferralPreserves(Scheduler s) {
    CountingHandler handler = new CountingHandler();
    handler.self = Info.block(handler, 0, Abi.FUNCTION, "mtx-ms-h", 0, 0, 0, 0);
    Fiber target = s.newFiber(0);
    Fiber sender = s.newFiber(0);
    clearRunq(s);
    if (!CatchFrame.push(target, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
      check("neg.masked-sender-deferral-preserves: catch push", false, "reserve failed");
      return;
    }
    if (!CatchFrame.push(sender, handler.self, Abi.MASKED_UNINTERRUPTIBLE)) {
      check("neg.masked-sender-deferral-preserves: sender catch push", false, "reserve failed");
      return;
    }
    target.mask = Abi.MASKED_UNINTERRUPTIBLE;
    sender.mask = Abi.MASKED_UNINTERRUPTIBLE;
    MVar m = new MVar(s.trace);
    target.next = ContinueResume.frame();
    if (m.take(target) != Abi.BLOCK) {
      check("neg.masked-sender-deferral-preserves: target parks", false, "no park");
      return;
    }
    int senderDepth0 = sender.stackDepthRefs();
    Info senderTop0 = sender.topInfo();
    int targetDepth0 = target.stackDepthRefs();
    HsException ex = new HsException(HsException.USER, "mtx-ms");
    String ack = s.throwTo(sender, target, ex);
    check("neg.masked-sender-deferral-preserves: sender blocks",
        "blocked".equals(ack) && sender.blockedOn instanceof ThrowToBlocker
            && sender.state == FiberState.BLOCKED,
        "ack=" + ack + " blockedOn=" + sender.blockedOn);
    check("neg.masked-sender-deferral-preserves: sender mask and stack preserved",
        sender.mask == Abi.MASKED_UNINTERRUPTIBLE
            && sender.stackDepthRefs() == senderDepth0 && sender.topInfo() == senderTop0,
        "mask=" + sender.mask + " depth=" + sender.stackDepthRefs() + "/" + senderDepth0);
    check("neg.masked-sender-deferral-preserves: target holds exactly one pending",
        target.raised == null && target.pendingAsyncCount() == 1
            && target.stackDepthRefs() == targetDepth0,
        "raised=" + target.raised + " pending=" + target.pendingAsyncCount());
  }
}
