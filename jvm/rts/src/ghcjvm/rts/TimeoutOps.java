// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * {@code System.Timeout.timeout} fast path (WO-W29AZ Deliverable 1).
 *
 * <p>Even when the timed action finishes immediately, base's non-threaded
 * fallback lowers {@code timeout micros act} to a watchdog {@code forkIO}
 * ({@code delay# micros >> throwTo parent ex}) plus an
 * {@code uninterruptibleMask_ (killThread watchdog)} on <em>every</em> call.
 * This helper replaces that pair with a lightweight {@link TimeoutEntry} on
 * the owning {@link Scheduler}'s {@link Queue} (zero watchdog fibers, zero
 * {@code killThread#} on the fast path), backed by the exact same
 * {@link Scheduler#throwTo} async-delivery machinery (masking, interruptible
 * wakeups, and {@link Fiber} state transitions are unchanged, INV-RTS-001 and
 * INV-RTS-002).
 *
 * <p>Entry protocol (driven by the {@code System.Timeout.timeout1} compiler
 * intrinsic; see {@code TimeoutIntrinsic}):
 *
 * <ol>
 *   <li>{@code micros == 0} returns the {@code Nothing} value inline without
 *       running the action (exact base semantics).</li>
 *   <li>{@code micros < 0} (or shapes the intrinsic cannot prove, or fibers
 *       without a scheduler) declines with {@link #FALLBACK} so the caller
 *       runs the unmodified base body ({@code Just <$> f}, no watchdog by
 *       base's own guards).</li>
 *   <li>{@code micros > 0} arms a {@link TimeoutEntry}, pushes a compiled
 *       {@link CatchFrame} (this invocation's entry stored directly as the
 *       handler closure, with the custom {@link #HANDLER_TRAMPOLINE}) plus
 *       the shared {@link #POP_INFO} return point, and invokes the action
 *       via {@link Apply#applyVoid}.</li>
 * </ol>
 *
 * <p>Completion ({@link #POP_INFO}): cancels the entry in O(1)
 * (volatile flag plus one {@link RtsLock#LOCK} prune, zero {@code killThread#}),
 * scrubs a concurrently fired but undelivered {@code Timeout} for exactly this
 * invocation (revoke plus owner-inbox removal, mirroring
 * {@code GHC.Event}'s stale-timeout drain), wraps the result in the real
 * {@code Just} constructor, and returns to the caller.
 *
 * <p>Expiry ({@link Queue#fireDue}): delivers {@code HsException(USER,
 * entry)} through {@link Scheduler#postToOwner} with a never-scheduled
 * per-fire sender, so the owner's exact {@code throwTo} path (dead-target
 * drop, mask-aware {@link AsyncHarness} delivery, cross-capability
 * {@link Fiber#refreshPollFlags}) applies unmodified. The catch handler
 * matches by entry identity only, so nested {@code timeout}s disambiguate
 * exactly: an inner timeout's fire never satisfies an outer handler, and the
 * mismatch leg cancels the abandoned entry (no late spurious fire) before
 * re-raising.
 *
 * <p>Timeout token identity (INV-TEST-002 FACT): the token is the
 * {@link TimeoutEntry} itself (an opaque internal object rendering as
 * {@code <<timeout>>}). The handler receives it as the exception payload, so
 * matching is one reference compare with no type matching and no allocation.
 * A user {@code catch} that intercepts another timeout's in-flight token
 * observes this opaque value rather than base's {@code Timeout Unique}
 * closure (documented divergence in an untested corner: rethrowing preserves
 * the owning timeout's exact disambiguation; only the {@code Show} rendering
 * of an intercepted token differs).
 *
 * <p>Invariants: no new {@link Fiber} fields; the explicit Haskell stack
 * carries all semantic state at safe points (INV-STACK-001..005); no Java
 * monitors are held across Haskell execution; cancellation never parks;
 * every exit path (normal completion, handler match, handler mismatch,
 * reserve failure before any push) leaves no armed entry behind.
 *
 * <p>B3 inline budget: See Note [B3 ThrowTo-Stm Inline Budget] in {@link
 * Stm}. Queue maintenance runs one locked scan per mutation ({@link
 * #removeAndRefresh}, {@link #scrubAfterComplete}, {@link #selectDueLocked}
 * remove and recompute the minimum together instead of a remove scan plus
 * a second full refresh scan); verdicts, counts, and minima identical.
 */
public final class TimeoutOps {
  private TimeoutOps() {}

  /**
   * Decline sentinel returned by {@link #enterTimeout} when the fast path
   * does not apply. Negative: no {@link Abi} status is negative, so this
   * cannot collide with a real dispatcher status.
   */
  public static final int FALLBACK = -1;

  // ---------------------------------------------------------- synthetic frames

  /**
   * Shared completion return point pushed above the compiled catch frame by
   * {@link #enterTimeout}. Runs {@link PopTimeout}: cancels/scrubs/wraps,
   * pops the fused catch inline, and returns {@link Abi#RETURN} to the
   * caller's continuation with the {@code Maybe} value in {@code r[0]}.
   * {@code 0W1R}: the value lane only (matches the declared result reps of a
   * one-result return point, so checking-mode live-extent verification
   * passes). Must differ from {@link #POPCATCH_INFO}: the pop marker below
   * and this completion point above occupy adjacent ref slots, and both the
   * inline pop and the completion reader tell them apart by identity.
   */
  public static final Info POP_INFO =
      Info.block(new PopTimeout(), 0, Abi.RETURN_POINT, "<timeout-pop>", 0, 1, 0, 1);

  /**
   * Pop marker for the fused compiled catch installed by
   * {@link #enterTimeout}. Carries no executable behavior: the action's
   * normal completion lands on {@link #POP_INFO} above, and raises unwind
   * through both markers to the compiled catch. Its code faults loudly if it
   * ever executes (unreachable by construction; a loud fault beats silently
   * consuming the wrong frame).
   */
  public static final Info POPCATCH_INFO =
      Info.block(new UnreachablePopCatch(), 0, Abi.RETURN_POINT, "<timeout-popcatch>", 0, 1, 0,
          1);

  /**
   * Custom catch trampoline for this invocation's {@link TimeoutEntry}
   * (stored directly as the compiled catch's handler closure, no
   * {@link Pap}).
   *
   * <p>Deliberately <em>not</em> the {@link CatchFrame#standardTrampoline}:
   * the standard direct-apply and legacy trampoline legs both run the
   * handler through {@link Apply#applyRefVoid}, whose marker void frame
   * would then apply this value-staging handler's staged {@code Maybe}
   * result as a void function (fault). A Haskell handler returns an
   * {@code IO} action for that void frame to run; this RTS handler stages
   * the final value itself, so it runs bare on the legacy install path
   * ({@code r[1]} the entry token, {@code r[0]} the raised payload) and
   * returns it straight to the continuation below the catch. The name
   * must not end in {@code "<catch-handler>"} or the standard direct-apply
   * leg would claim it.
   */
  public static final Info HANDLER_TRAMPOLINE =
      Info.block(new TimeoutTrampoline(), 0, Abi.FUNCTION, "<timeout-handler>",
          0, 2, 0, 0);

  /**
   * Never-dispatched sender terminator (belt and suspenders: timer senders
   * are created {@link FiberState#DONE} and are never enqueued, so this never
   * runs; if one ever were readied, it terminates immediately).
   */
  private static final Info DOOM_INFO =
      Info.block(new Doom(), 0, Abi.FUNCTION, "<timeout-sender>", 0, 0, 0, 0);

  // ------------------------------------------------------------------ entries

  /**
   * One armed timeout: the token, the deadline, and the per-invocation
   * linkage. The token identity is this object itself.
   */
  public static final class TimeoutEntry {
    final Queue queue;
    final Fiber target;
    /**
     * Target generation at arm time (the canonical holder then installed);
     * stamped onto the fired request so owner apply can drop a timeout
     * that surfaces after the target shell was recycled (see
     * {@code AsyncReq.targetGeneration}). Captured here, never re-read at
     * fire time: re-reading then could stamp the replacement generation.
     * Null when the target had minted no holder yet at arm time.
     */
    final ThreadId targetHolder;
    final long deadlineNanos;
    /** Real {@code Just} constructor info (intrinsic) or a test double. */
    final Object justInfo;
    /** Real {@code Nothing} singleton (intrinsic) or a test sentinel. */
    final Object nothingValue;
    long id;
    /** Set at fire (delivery owns the request from here on). */
    volatile AsyncReq req;
    /** Set at fire (for the owner-inbox scrub in {@link #complete}). */
    volatile MessageThrowTo msg;
    volatile boolean cancelled;
    volatile boolean consumed;
    volatile boolean fired;

    TimeoutEntry(Queue queue, Fiber target, long deadlineNanos,
        Object justInfo, Object nothingValue) {
      if (queue == null || target == null) {
        throw new NullPointerException("timeout entry");
      }
      this.queue = queue;
      this.target = target;
      this.targetHolder = target.threadId;
      this.deadlineNanos = deadlineNanos;
      this.justInfo = justInfo;
      this.nothingValue = nothingValue;
    }

    @Override
    public String toString() {
      return "<<timeout>>";
    }
  }

  /**
   * Per-scheduler armed-timeout set. Entries are few (one per live
   * {@code timeout} call), so a plain list with linear scans keeps the
   * uncontended arm/cancel/fire paths allocation-free. Guarded by
   * {@link RtsLock#LOCK}; {@link #nextDeadlineNanos} is volatile for the
   * lock-free ingress probe.
   */
  public static final class Queue {
    final Scheduler sched;
    final ArrayList<TimeoutEntry> entries = new ArrayList<>();
    long nextId = 1L;
    volatile long nextDeadlineNanos = Long.MAX_VALUE;

    public Queue(Scheduler sched) {
      if (sched == null) {
        throw new NullPointerException("timeout queue");
      }
      this.sched = sched;
    }

    /**
     * True when a live entry (unfired, uncancelled, unconsumed) targets
     * {@code f}: someone can still wake that fiber by {@code throwTo}, so
     * an empty-read-set STM retry may park on it instead of aborting (T5866,
     * see {@code StmTxn.parkRetry}).
     */
    boolean hasArmedFor(Fiber f) {
      synchronized (RtsLock.LOCK) {
        for (TimeoutEntry e : entries) {
          if (e.target == f && !e.cancelled && !e.consumed && !e.fired) {
            return true;
          }
        }
        return false;
      }
    }

    /** Lock-free due probe for the scheduler ingress (mirrors TimerService). */
    public boolean hasDueFast() {
      long min = nextDeadlineNanos;
      if (min == Long.MAX_VALUE) {
        return false;
      }
      return System.nanoTime() >= min;
    }

    /**
     * B3 single-scan abandon (See Note [B3 ThrowTo-Stm Inline Budget] in
     * {@link Stm}): heap prune plus minimum recompute in one locked pass
     * instead of a remove scan plus a second full refresh scan. The
     * resulting set and minimum equal {@code entries.remove(e)} followed by
     * a full recompute. Caller holds no lock; takes it here.
     */
    void removeAndRefresh(TimeoutEntry e) {
      synchronized (RtsLock.LOCK) {
        long min = Long.MAX_VALUE;
        for (int i = entries.size() - 1; i >= 0; i--) {
          TimeoutEntry c = entries.get(i);
          if (c == e) {
            entries.remove(i);
          } else if (!c.cancelled && !c.consumed && !c.fired && c.deadlineNanos < min) {
            // Note [Dead entries never bound the minimum]: a settled entry
            // (cancelled/consumed/fired) can still be listed when its flag
            // won a race against this scan (e.g. completeAndWrap marks
            // consumed before its locked scrub). Letting its deadline bound
            // nextDeadlineNanos makes hasDueFast/fireDue spin on a deadline
            // nothing can ever fire.
            min = c.deadlineNanos;
          }
        }
        nextDeadlineNanos = min;
      }
    }

    /**
     * B3 single-scan due selection (See Note [B3 ThrowTo-Stm Inline Budget]
     * in {@link Stm}): settle-plus-remove every due entry and recompute the
     * minimum over the survivors in the same locked pass. Settled
     * (cancelled/consumed/fired) entries are pruned from the list and never
     * bound the minimum (see Note [Dead entries never bound the minimum]
     * in {@link #removeAndRefresh}); their settlement fields stay readable
     * on the entry object for the completion/catch scrubs.
     * Caller holds {@link RtsLock#LOCK}.
     *
     * @return due entries in heap order, or null when none fired.
     */
    List<TimeoutEntry> selectDueLocked(long now) {
      List<TimeoutEntry> due = null;
      long min = Long.MAX_VALUE;
      for (int i = entries.size() - 1; i >= 0; i--) {
        TimeoutEntry e = entries.get(i);
        if (e.cancelled || e.consumed || e.fired) {
          entries.remove(i);
          continue;
        }
        if (e.deadlineNanos <= now) {
          e.fired = true;
          entries.remove(i);
          if (due == null) {
            due = new ArrayList<>(4);
          }
          due.add(e);
        } else if (e.deadlineNanos < min) {
          min = e.deadlineNanos;
        }
      }
      nextDeadlineNanos = min;
      return due;
    }
  }

  // ------------------------------------------------------------------- entry

  static long nowNanos() {
    return System.nanoTime();
  }

  /**
   * Timeout intrinsic entry: unbox, gate, arm, push frames, invoke.
   *
   * @param f the calling fiber (runs on its owner carrier; holds no locks)
   * @param nBoxed the boxed {@code Int} micros argument
   * @param action the {@code IO a} action closure
   * @param iHashInfo the real {@code I#} constructor info (identity gate)
   * @param justInfo the real {@code Just} constructor info for the wrap
   * @param nothingValue the real {@code Nothing} singleton for {@code n == 0}
   * @return {@link #FALLBACK} to run the unmodified base body, or a
   *     dispatcher status to return verbatim ({@link Abi#RETURN} with the
   *     {@code Nothing} value staged for {@code n == 0}; otherwise the
   *     {@link Apply#applyVoid} status with catch frames installed).
   */
  public static int enterTimeout(
      Fiber f, Object nBoxed, Object action, Info iHashInfo, Info justInfo, Object nothingValue) {
    if (!(nBoxed instanceof Con.W1 w) || w.info != iHashInfo) {
      return FALLBACK;
    }
    long micros = w.w0;
    if (micros == 0) {
      // Exact base semantics: return Nothing without running the action.
      if (nothingValue == null) {
        return FALLBACK;
      }
      f.r[0] = nothingValue;
      f.r[1] = null;
      return Abi.RETURN;
    }
    if (micros < 0) {
      // Exact base semantics: Just <$> f with no watchdog. The unmodified
      // base body implements this without forking; stay out of its way.
      return FALLBACK;
    }
    Scheduler s = f.scheduler;
    if (s == null || action == null || justInfo == null) {
      return FALLBACK;
    }
    Queue q = s.timeoutQueue();
    if (q == null) {
      return FALLBACK;
    }
    // Cover the catch (1W3R incl. popCatch) plus the completion point (0W1R)
    // under one check: either everything fits or nothing is pushed.
    if (!f.reserve(1, 5)) {
      return f.reserveFailed();
    }
    TimeoutEntry e = arm(q, f, micros, justInfo, nothingValue);
    // The entry itself is the handler closure (read back by POP_INFO and by
    // the custom trampoline): zero watchdog fibers, zero killThread#, and now
    // zero handler Pap allocations on the fast path either.
    if (!CatchFrame.pushCompiledWithPop(
        f, HANDLER_TRAMPOLINE, e, f.mask, POPCATCH_INFO)) {
      // Unreachable after the (1,5) reserve above (the fused push reserves
      // (1,4)); fail-closed with no partial frame and the entry still armed
      // is NOT acceptable, so cancel before surfacing the fault.
      cancelAndPrune(e);
      return f.reserveFailed();
    }
    f.pushContinuation(POP_INFO);
    return Apply.applyVoid(f, action);
  }

  /**
   * Arm one entry on {@code q}. Caller holds no locks. Invalidates the
   * single-fiber unbounded speculation exactly like {@link TimerService#arm}
   * (an armed timeout can interrupt an unbounded loop).
   *
   * <p>See Note [Timeout deadline saturation].
   */
  static TimeoutEntry arm(Queue q, Fiber target, long micros, Object justInfo, Object nothingValue) {
    long now = nowNanos();
    // Note [Timeout deadline saturation]
    // The old threshold test (micros > MAX/1000 - 1) left a residue window:
    // micros just below the threshold still overflows when the live clock
    // sits above (MAX - micros*1000) ~ always, since nanoTime is far past
    // 1807ns ~ so a ~292k-year timeout wrapped to a negative deadline and
    // fired immediately (never-early violated). Exact overflow detection on
    // both the micros-to-nanos scale and the clock addition saturates every
    // out-of-range deadline to Long.MAX_VALUE, which fireDue can never reach.
    // micros <= 0 is out of contract (enterTimeout only arms micros > 0);
    // exact arithmetic keeps in-range non-positive values due-or-past
    // instead of wrapping; only a product that itself overflows saturates.
    long deadline;
    try {
      deadline = Math.addExact(now, Math.multiplyExact(micros, 1_000L));
    } catch (ArithmeticException overflow) {
      // Beyond ~292k years the timer never fires (base would wrap the delay
      // the same way in practice: unobservable).
      deadline = Long.MAX_VALUE;
    }
    TimeoutEntry e = new TimeoutEntry(q, target, deadline, justInfo, nothingValue);
    synchronized (RtsLock.LOCK) {
      e.id = q.nextId++;
      q.entries.add(e);
      if (deadline < q.nextDeadlineNanos) {
        q.nextDeadlineNanos = deadline;
      }
    }
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    return e;
  }

  /**
   * Idempotent abandon: flag plus heap prune under one lock section. Runs on
   * every non-completion exit (handler match on an already-fired entry,
   * handler mismatch abandoning an inner timer to an outer expiry, reserve
   * failure after arming).
   */
  static void cancelAndPrune(TimeoutEntry e) {
    e.cancelled = true;
    e.queue.removeAndRefresh(e);
  }

  /**
   * Normal-completion path (runs as {@link #POP_INFO} with the action's
   * value in {@code r[0]}): cancel/scrub exactly this invocation, revoke a
   * concurrently fired request, remove an undrained fire message from the
   * owner inbox, wrap the value in {@code Just}, and leave {@code r[0]} for
   * the caller's continuation.
   */
  static void completeAndWrap(Fiber f, TimeoutEntry e) {
    e.consumed = true;
    e.cancelled = true;
    scrubAfterComplete(e);
    Object v = f.r[0];
    f.r[1] = null;
    f.r[0] = new Con.R1((Info) e.justInfo, v);
    // Best-effort allocation charge (mirrors the nursery charge the
    // unmodified base body would pay for its Just cell). Test doubles with
    // synthetic infos refuse the size query and skip the charge.
    try {
      int words = HeapClosureOps.constructorSizeWords((Info) e.justInfo);
      AllocationCharge.chargeAfterSuccess(f, 8L * words);
    } catch (IllegalStateException | ClassCastException refused) {
      // Synthetic test info (or a non-constructor double): no charge.
    }
  }

  /**
   * B3 single-section completion scrub (See Note [B3 ThrowTo-Stm Inline
   * Budget] in {@link Stm}): heap prune, minimum recompute, request revoke,
   * and owner-inbox scrub in one locked pass with the same verdicts as the
   * old remove/refresh/revoke/scrub sequence. Caller holds no lock.
   */
  private static void scrubAfterComplete(TimeoutEntry e) {
    Queue q = e.queue;
    synchronized (RtsLock.LOCK) {
      long min = Long.MAX_VALUE;
      for (int i = q.entries.size() - 1; i >= 0; i--) {
        TimeoutEntry c = q.entries.get(i);
        if (c == e) {
          q.entries.remove(i);
        } else if (!c.cancelled && !c.consumed && !c.fired && c.deadlineNanos < min) {
          // Dead entries never bound the minimum (Note in removeAndRefresh).
          min = c.deadlineNanos;
        }
      }
      q.nextDeadlineNanos = min;
      AsyncReq req = e.req;
      if (req != null) {
        req.claimRevoked();
      }
      MessageThrowTo msg = e.msg;
      if (msg != null) {
        int capId = e.target.capId;
        if (capId >= 0 && capId < q.sched.caps.size()) {
          q.sched.caps.get(capId).inbox.removeIf(m -> m == msg);
        }
      }
    }
  }

  /**
   * Catch-handler path (runs via the custom {@link #HANDLER_TRAMPOLINE} with
   * the entry token in {@code r[1]} and the raised payload in {@code r[0]}).
   * Always abandons this invocation's entry first (an outer expiry passing
   * through cancels the abandoned inner timer, so it can never fire late).
   * On an identity match the payload IS this entry: restore the raise-context
   * mask exactly like {@link MaskFrame#run} (plus the conditional special
   * drop of {@link MaskFrame#finishInline}'s positive branch), stage this
   * entry's {@code Nothing}, and return {@link Abi#RETURN} straight to the
   * continuation below the catch (no void frame: this handler stages the
   * final value, not an {@code IO} action). Otherwise re-raise the foreign
   * payload untouched (the mask-restore frame above unwinds itself).
   */
  static int catchTimeout(Fiber f, Object tokenObj, Object exObj) {
    if (!(tokenObj instanceof TimeoutEntry e)) {
      // Fail-closed: an unknown token cannot be matched; propagate.
      f.r[1] = null;
      return f.raiseUser(exObj);
    }
    cancelAndPrune(e);
    if (exObj != e) {
      f.r[1] = null;
      return f.raiseUser(exObj);
    }
    if (f.topInfo() == MaskFrame.frame()) {
      f.popR();
      f.mask = (int) f.popW();
      if (f.specialTop != 0) {
        f.dropTopSpecialIf(MaskFrame.frame());
      }
    }
    f.r[0] = e.nothingValue;
    f.r[1] = null;
    // Exact MaskFrame.finishInline negative-branch tail: zero the fuel when
    // a delivery could be due instead of running the caller's continuation
    // under a stale poll word (INV-RTS-002). The generated catch site with a
    // tail handler returns RETURN unconditionally from here.
    if (f.pollFlags != 0 || (!RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync())) {
      f.fuel = 0L;
    }
    return Abi.RETURN;
  }

  // -------------------------------------------------------------------- fire

  /**
   * Fire all due entries: selection under {@link RtsLock#LOCK} (settle plus
   * heap removal, exactly once), delivery outside the guard via
   * {@link Scheduler#postToOwner} with a never-scheduled per-fire sender, so
   * the owner's exact {@code throwTo} path applies. Call from the scheduler
   * ingress alongside {@link TimerService#fireDue}.
   */
  public static int fireDue(Queue q) {
    if (q == null) {
      return 0;
    }
    long min = q.nextDeadlineNanos;
    if (min == Long.MAX_VALUE) {
      return 0;
    }
    if (nowNanos() < min) {
      return 0;
    }
    List<TimeoutEntry> due;
    synchronized (RtsLock.LOCK) {
      due = q.selectDueLocked(nowNanos());
    }
    if (due == null) {
      return 0;
    }
    for (TimeoutEntry e : due) {
      deliver(e);
    }
    // Same invalidation as TimerService.fireDue: a fired timeout interrupts
    // the unbounded lane before the posted wakes are applied.
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    return due.size();
  }

  /**
   * Post one fired entry as a mask-aware {@link MessageThrowTo} to the
   * target's owner. The sender is a fresh {@link FiberState#DONE} fiber that
   * is never enqueued or dispatched (release paths observe no block and, at
   * worst, the trace line); delivery, masking, and death handling are the
   * unmodified owner-apply path.
   */
  private static void deliver(TimeoutEntry e) {
    Scheduler s = e.queue.sched;
    Fiber target = e.target;
    int capId = target.capId;
    if (capId < 0 || capId >= s.caps.size()) {
      // Target migrated away or scheduler torn down: drop (the entry is
      // already settled and removed; nobody can observe it).
      return;
    }
    HsException ex = new HsException(HsException.USER, e);
    Fiber sender = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    sender.scheduler = s;
    sender.capId = capId;
    sender.state = FiberState.DONE;
    sender.next = DOOM_INFO;
    AsyncReq req = s.harnessOf(target).prepare(ex, "timeout", sender);
    // Generation stamp from arm time (never a fire-time re-read, which
    // could name a recycled replacement); null only when no holder had
    // been minted at arm, in which case apply keeps the legacy path.
    req.targetGeneration = e.targetHolder;
    e.req = req;
    MessageThrowTo msg = new MessageThrowTo(target, sender, ex, true);
    e.msg = msg;
    try {
      s.postToOwner(target, msg);
    } catch (IllegalArgumentException dropped) {
      // Cap vanished between the bounds check and the post: drop, mirroring
      // the owner-apply dead-target leg (release is a trace-only no-op for a
      // never-blocked DONE sender).
    }
  }

  /**
   * Owner-apply hook for {@link Scheduler}: resolve a timeout fire message
   * to its entry. Returns the entry when the message's exception payload is
   * a {@link TimeoutEntry}, else null (all other messages flow unchanged).
   */
  public static TimeoutEntry entryForMessage(MessageThrowTo msg) {
    if (msg == null || msg.exception() == null) {
      return null;
    }
    Object payload = msg.exception().payload();
    return payload instanceof TimeoutEntry e ? e : null;
  }

  /**
   * Whether the scheduler ingress has a due timeout without taking a lock.
   * Null-safe (a scheduler that never armed a timeout reports none).
   */
  public static boolean hasDueFast(Queue q) {
    return q != null && q.hasDueFast();
  }

  // ------------------------------------------------------------ frame bodies

  /** Shared completion return point (see {@link #POP_INFO}). */
  private static final class PopTimeout extends Code {
    private PopTimeout() {}

    @Override
    public int run(int label, Fiber f) {
      int depth = f.stackDepthRefs();
      // Read this invocation's entry from the catch frame below BEFORE the
      // inline pop nulls the slots: [..., savedW, entry, trampoline,
      // COMPILED, POPCATCH, POP] with rsp just past POP.
      Object[] rs = f.rs;
      int p = f.rsp;
      if (p < 5
          || rs[p - 1] != POP_INFO
          || rs[p - 2] != POPCATCH_INFO
          || rs[p - 3] != CatchFrame.compiledFrame()) {
        return f.fault("timeout-pop without its compiled catch");
      }
      Object tokObj = rs[p - 5];
      if (!(tokObj instanceof TimeoutEntry e)) {
        return f.fault("timeout-pop without its token entry");
      }
      completeAndWrap(f, e);
      // Pop this completion point first, exposing the fused compiled catch
      // below, then inline-pop the catch exactly like the generated
      // <catch-pop> body (async/fuel decline already popped and zeroed fuel,
      // like the generated bounceRet); either way control returns to the
      // caller's continuation with the Maybe value in r[0]. Without the
      // self-pop the top stays POP_INFO, the inline pop declines with the
      // stack untouched, and RETURN re-enters this body wrap-allocating
      // forever (OOM at completeAndWrap).
      f.popR(); // POP_INFO
      CatchFrame.popCompiledInline(f, POPCATCH_INFO, depth - 1);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return POP_INFO;
    }
  }

  /** Custom catch trampoline (see {@link #HANDLER_TRAMPOLINE}). */
  private static final class TimeoutTrampoline extends Code {
    private TimeoutTrampoline() {}

    @Override
    public int run(int label, Fiber f) {
      // Legacy-install register contract (see CatchFrame.installLegacyCold):
      // the entry token rides in r[1], the raised payload in r[0].
      // catchTimeout clears r[1]; the match leg stages Nothing in r[0] and
      // the mismatch leg re-raises, so no slot keeps the entry alive.
      Object token = f.r[1];
      Object ex = f.r[0];
      return catchTimeout(f, token, ex);
    }

    @Override
    public Info info(int label) {
      return HANDLER_TRAMPOLINE;
    }
  }

  /** Unreachable pop-marker body (see {@link #POPCATCH_INFO}). */
  private static final class UnreachablePopCatch extends Code {
    private UnreachablePopCatch() {}

    @Override
    public int run(int label, Fiber f) {
      return f.fault("timeout popcatch executed");
    }

    @Override
    public Info info(int label) {
      return POPCATCH_INFO;
    }
  }

  /** Never-dispatched timer-sender terminator. */
  private static final class Doom extends Code {
    private Doom() {}

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return DOOM_INFO;
    }
  }
}
