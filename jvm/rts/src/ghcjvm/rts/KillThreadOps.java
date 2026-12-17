// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code killThread#} seam: synchronous delivery through the existing
 * {@code throwTo} handshake ({@link Scheduler#throwTo} plus {@link
 * ThrowToBlocker} acknowledgement).
 *
 * <p>Pinned shape ({@code GHC.Internal.Prim}): {@code killThread# :: ThreadId#
 * -> a -> State# s -> State# s}. The Hello witness ({@code
 * GHC.Internal.IO.Handle.Internals}, {@code $wdo_operation} augments an IO
 * error then kills the calling thread) calls it as {@code op killThread#}
 * with args {@code [ThreadId# ipv3, lifted $wdo_operation_sat, State#
 * void#]} and {@code result_reps []}: the target arrives as the O1 direct
 * holder on the ref lane, the exception as a lifted closure (a {@code
 * SomeException} application), the state token as void.
 *
 * <p>Pinned contract (stable-ghc-9.14): {@code throwTo} <em>is</em> {@code
 * killThread#} ({@code GHC.Internal.Conc.Sync.throwTo} applies {@code
 * killThread#} directly; {@code killThread tid = throwTo tid ThreadKilled})
 * and does not return until the exception has been raised in the target.
 * {@code stg_killThreadzh} calls C {@code throwTo} and, on a non-null
 * message, records the blocker and jumps to {@code stg_block_throwto}
 * ({@code BlockedOnMsgThrowTo}); a null message returns at once. A target
 * that is already dead ({@code ThreadComplete}/{@code ThreadKilled}) yields
 * {@code THROWTO_SUCCESS}: killing a finished thread is an immediate no-op
 * success — no block, no error.
 *
 * <p>This seam therefore delegates every live-target decision to {@link
 * Scheduler#throwTo} and maps its acknowledgement to the dispatcher status:
 *
 * <ul>
 *   <li>self-kill arms the raise at once under every mask (the bounce) and
 *       returns {@link Abi#RAISE} so generated code unwinds immediately;
 *   <li>cross-fiber {@code delivered} (owner synchronous raise) returns
 *       {@link Abi#CONTINUE} — the pinned null-message fast path, sender
 *       never parked;
 *   <li>cross-fiber {@code blocked} parks the sender on a {@link
 *       ThrowToBlocker} until the target's owner acknowledges the raise (or
 *       the target's death) and returns {@link Abi#BLOCK} — the scheduler
 *       transition bounce; the sender resumes at its explicit-stack
 *       continuation;
 *   <li>{@code dead} (DONE or faulted at any point) returns {@link
 *       Abi#CONTINUE}: the pinned {@code THROWTO_SUCCESS} no-op. There is
 *       deliberately no DONE pre-check of our own — every dead interleaving
 *       (already finished, finished mid-call, died before the owner applies
 *       the posted message) funnels through the same {@code targetDone} /
 *       owner-drop rule, so the outcome is success in all timings, never a
 *       throw in one timing and a return in another. The only timing-visible
 *       difference is the transient one pinned itself has: immediate {@code
 *       CONTINUE} versus {@code BLOCK} followed by a {@code dead}
 *       acknowledgement wake.
 * </ul>
 *
 * <p>Masking and interruptibility are preserved (INV-RTS-002): this seam adds
 * no mask bypass and no delivery predicate of its own — a masked target
 * queues the request (delivered at an interruptible wait while still
 * masked under MaskedInterruptible, otherwise when it unmasks), exactly
 * as for {@code throwTo}, and the sender stays parked meanwhile.
 *
 * <p>No Java-stack-held Haskell state at safe points (INV-STACK-001..004):
 * a cross-fiber kill requires the sender's explicit-stack continuation
 * (a {@code ResumePoint} in {@code sender.next}) <em>before</em> the
 * handshake runs, so a {@link Abi#BLOCK} return always preserves a runnable
 * {@code f.next} for the release wake; direct calls stay bounded and every
 * scheduler transition bounces through {@link Abi#BLOCK}/{@link Abi#RAISE}.
 *
 * <p>Loud refusals (protocol tripwires, never quiet defaults): null sender /
 * holder / exception; a {@code ThreadId#} arg that is not the fiber's
 * canonical {@link ThreadId} holder (the installed memo on the fiber,
 * read directly under {@link RtsLock#LOCK} — resolution never mints a new
 * holder, so a stale kill cannot create one; a forged or foreign holder
 * fails closed). The
 * one non-refusal non-canonical shape is an authentic-retired stale
 * generation (See Note [ThreadId Lifetime Retirement] in {@link ThreadId}):
 * its thread is dead, so it takes the same pinned no-op success as a dead
 * target and never delivers into the shell's replacement generation;
 * scheduler-unknown or cross-scheduler parties; a cross-fiber kill with no
 * sender continuation installed; an unexpected handshake acknowledgement.
 * A dead target is <em>not</em> a refusal: it is pinned no-op success.
 */
public final class KillThreadOps {
  private KillThreadOps() {}

  // Committed on (w271-s3a): completes the w263b-02 retirement
  // Scheduler.isFastRuntime already folded; see the matching note in MVar.
  private static final boolean FAST_RUNTIME = true;

  /**
   * Wave 35A: startup fold of the plain {@code -Dghcjvm.allowUserFfi=true}
   * grant for the cross-scheduler park gate below. Previously every
   * cross-scheduler kill paid a synchronized {@code System.getProperty} map
   * read; the steady state is now a static-field read. The live {@link
   * Scheduler#isAllowUserFfi} fallback still honors mid-JVM toggles whenever
   * the flag was unset at startup. Scoped to {@code allowUserFfi} alone
   * (not the {@link #FAST_RUNTIME} disjunction): the gate below tests only
   * the FFI grant, and a {@code fastRuntime}-only launch must keep refusing
   * cross-scheduler kills exactly as before.
   */
  private static final boolean ALLOW_USER_FFI_GRANTED = Boolean.getBoolean("ghcjvm.allowUserFfi");

  /*
   * Note [Kill Cold Refusal and Cross-Scheduler Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `killThread` is the hottest entry in this seam (every `throwTo` round
   * funnels through it) and must stay compact for C2 (`Code` length `<=
   * 325`B, `FreqInlineSize`): the hot body keeps only the null guards, the
   * scheduler-identity split, the fiber-private USER-wrapper reuse, and the
   * two same-scheduler acknowledgement maps. Every loud refusal builder
   * (all string concatenations live here, never on the hot path), the
   * holder/canonical/unknown resolution, and the whole cross-scheduler
   * park gate (FFI grant probe plus cross-scheduler park call) move to
   * cold out-of-line helpers with byte-identical exception types,
   * messages, check order, and `throwTo` semantics (INV-RTS-002,
   * INV-STACK-001..004). C2 inlines the small hot shape back at callers;
   * the cold helpers stay out of line behind their uncommon-trap throws.
   */
  /**
   * Wave 33L: gate for bounded-tail inline continuation resume after a
   * synchronous {@link #killThread} ({@link Abi#CONTINUE}). Declines in
   * checking mode, without fast runtime, or when any poll/async delivery is
   * armed so checking fibers keep exercising the exact {@code Abi.RETURN}
   * boundary and pending async work drains promptly (INV-RTS-002).
   */
  public static boolean canResumeInline(Fiber f) {
    // Wave 29AF: queued-async probe behind the no-async-throw switchpoint
    // (same shape as MaskFrame.finishInline): verdict-identical, skips the
    // virtual isEmpty call while no throwTo was ever queued.
    return FAST_RUNTIME
        && !f.checking
        && f.pollFlags == 0
        && (RtsSwitchPoints.isNoAsyncThrow() || !f.hasPendingAsync());
  }

  /**
   * Deliver {@code exceptionClosure} to the thread named by {@code tidArg},
   * blocking the sender until the target raises it (pinned {@code throwTo}
   * synchrony).
   *
   * @param sender the calling fiber; parks on a {@link ThrowToBlocker} while
   *     delivery is pending and resumes at {@code sender.next}
   * @param tidArg the {@code ThreadId#} holder (ref lane)
   * @param exceptionClosure the lifted exception closure (becomes the {@link
   *     HsException#USER} payload)
   * @return {@link Abi#RAISE} when a self-kill armed the raise (unwind now),
   *     {@link Abi#BLOCK} when the sender parked for the delivery
   *     acknowledgement (resume at the continuation when woken), {@link
   *     Abi#CONTINUE} when delivery completed synchronously or the target
   *     is dead (sender proceeds)
   * @throws NullPointerException when any argument is null
   * @throws IllegalArgumentException for a non-holder {@code ThreadId#} arg,
   *     an unknown thread, or a cross-scheduler kill
   * @throws IllegalStateException for a non-canonical holder, a cross-fiber
   *     kill with no sender continuation, or an unexpected acknowledgement
   */
  public static int killThread(Fiber sender, Object tidArg, Object exceptionClosure) {
    if (sender == null) {
      throw refuseNull("killThread#: sender fiber");
    }
    if (tidArg == null) {
      throw refuseNull("killThread#: ThreadId#");
    }
    if (exceptionClosure == null) {
      throw refuseNull("killThread#: exception");
    }
    // See Note [Kill Cold Refusal and Cross-Scheduler Outlining].
    Fiber target = canonicalTarget(tidArg);
    // W13-0: any killThread# (even a dead-target no-op) ends
    // no-async-throw speculation at a global safepoint; idempotent.
    RtsSwitchPoints.invalidateNoAsyncThrow();
    if (target == null) {
      // Authentic-retired stale generation (See Note [ThreadId Lifetime
      // Retirement] in ThreadId): the named thread is dead and its shell may
      // already serve a replacement. Pinned THROWTO_SUCCESS no-op — never
      // deliver into the replacement, never refuse a genuine stale holder.
      return Abi.CONTINUE;
    }
    // One scoped pin (taken in canonicalTarget) held only for this single
    // dispatch and released in finally on every return and throw path —
    // never transferred to a parked sender: after a BLOCK return the
    // posted request is generation-stamped (see AsyncReq) and live
    // waits/pending on the target block pooling while it can still
    // deliver, so no pin needs to outlive the dispatch itself.
    try {
      return dispatchResolved(sender, target, exceptionClosure);
    } finally {
      releaseHolderPin(target);
    }
  }

  /** Cold dispatch for a validated canonical target (pin already taken). */
  private static int dispatchResolved(Fiber sender, Fiber target, Object exceptionClosure) {
    Scheduler senderSched = sender.scheduler;
    Scheduler targetSched = target.scheduler;
    if (senderSched == null || targetSched == null) {
      throw refuseUnknownScheduler();
    }
    if (senderSched != targetSched) {
      return killCrossScheduler(sender, targetSched, target, exceptionClosure);
    }
    // Wave 29Z: reuse the target's fiber-private USER wrapper for a repeated
    // payload (async/cancel rounds rethrow one closure per iteration) instead
    // of allocating a fresh HsException per kill; wrapper identity is
    // unobservable (handlers receive the payload, never the wrapper).
    HsException ex = target.wrapUserException(exceptionClosure);
    if (sender == target) {
      String ack = senderSched.throwTo(sender, target, ex);
      if ("dead".equals(ack)) {
        // Self already finished (test-only: DONE fibers never run code).
        return Abi.CONTINUE;
      }
      if ("delivered".equals(ack) || "blocked".equals(ack)) {
        // "delivered", or "blocked" when a different raise is already committed
        // (refuse-overwrite): either way a raise is pending, so unwind now.
        // The raise is armed on this fiber itself; quiescence (raised != null)
        // still declines pooling until the unwind completes the death.
        return Abi.RAISE;
      }
      // See Note [Kill Cold Refusal and Cross-Scheduler Outlining].
      throw refuseBadSelfAck(ack);
    }
    // Wave 35A mirror: the plain-RETURN_POINT resume check is a single
    // kind-word read covering the common running-with-continuation shape;
    // both disjuncts are pure, so the verdict matches hasResumeNext exactly
    // while skipping its two frame-identity calls on the hot path (the
    // uninterruptibleMask_ killThread cleanup in every timeout round lands
    // here with a plain RETURN_POINT continuation).
    if (!hasSenderContinuation(sender)) {
      // See Note [Kill Cold Refusal and Cross-Scheduler Outlining].
      throw refuseMissingContinuation();
    }
    String ack = senderSched.throwTo(sender, target, ex);
    if ("blocked".equals(ack)) {
      // Scoped pin ends with this dispatch (finally in killThread); the
      // posted request carries its generation stamp to owner apply.
      return Abi.BLOCK;
    }
    if ("delivered".equals(ack) || "dead".equals(ack)) {
      // "dead" is pinned THROWTO_SUCCESS: immediate no-op success.
      return Abi.CONTINUE;
    }
    throw refuseBadAck(ack);
  }

  /**
   * Cold holder/canonical/unknown resolution for {@link #killThread}.
   * See Note [Kill Cold Refusal and Cross-Scheduler Outlining].
   */
  private static Fiber canonicalTarget(Object tidArg) {
    if (!(tidArg instanceof ThreadId tid)) {
      throw refuseNotHolder(tidArg);
    }
    Fiber target = tid.fiber;
    if (target == null) {
      throw refuseUnknown(new NullPointerException("ThreadId.forFiber fiber"));
    }
    // Coordinated resolution (See Note [ThreadId Lifetime Retirement] in
    // ThreadId): under RtsLock the holder is exactly one of
    //   authentic-retired stale generation -> null (pinned dead no-op);
    //   canonical current generation (the installed memo itself)
    //                                         -> target, scoped pin taken;
    //   anything else (forged duplicate incl. same-id/lower-id, malformed,
    //   unknown fiber, checkout window)     -> loud refusal, no pin.
    // Retirement and checkout mutate (threadId, id, retired, witness) only
    // under this same lock, so the resolution can never observe a torn
    // generation. The memo is read directly and forFiber is never called
    // here: a stale kill must not mint (or resurrect) any holder, and a
    // null memo is a refusal, not a minting opportunity.
    synchronized (RtsLock.LOCK) {
      if (tid.isAuthenticRetiredFor(target)) {
        return null;
      }
      if (target.scheduler == null) {
        throw refuseUnknown(
            new IllegalArgumentException(
                "ThreadId.forFiber: fiber " + target.id + " has no scheduler"));
      }
      if (target.id < 1) {
        throw refuseUnknown(
            new IllegalArgumentException(
                "ThreadId.forFiber: fiber id " + target.id + " unassigned"));
      }
      ThreadId canon = target.threadId;
      if (canon == null) {
        throw refuseState("killThread#: non-canonical ThreadId# holder");
      }
      if (canon.fiber != target) {
        throw refuseUnknown(
            new IllegalStateException(
                "ThreadId.forFiber: foreign memo on fiber " + target.id));
      }
      if (canon != tid) {
        throw refuseState("killThread#: non-canonical ThreadId# holder");
      }
      target.holderPins++;
      return target;
    }
  }

  /**
   * Cold sender-continuation probe (See Note [Kill Cold Refusal and
   * Cross-Scheduler Outlining]): verdict-identical to the former inline
   * plain-RETURN_POINT-or-hasResumeNext shape.
   */
  private static boolean hasSenderContinuation(Fiber sender) {
    Info resumeNext = sender.next;
    boolean resumeReady = resumeNext != null && resumeNext.kind == Abi.RETURN_POINT;
    return resumeReady || Dispatcher.hasResumeNext(resumeNext);
  }

  /** Cold holder-pin release: drops one in-flight kill pin under RtsLock. */
  private static void releaseHolderPin(Fiber target) {
    synchronized (RtsLock.LOCK) {
      if (target.holderPins > 0) {
        target.holderPins--;
      }
    }
  }

  /**
   * Cold cross-scheduler park gate for {@link #killThread}.
   * See Note [Kill Cold Refusal and Cross-Scheduler Outlining].
   *
   * <p>Wave 29Z parity with the same-scheduler arm: the posted exception
   * reuses the target's fiber-private {@code USER} wrapper for a repeated
   * payload instead of allocating a fresh {@link HsException} per
   * cross-scheduler kill (async/cancel rounds rethrow one closure per
   * iteration). Wrapper identity is unobservable (handlers receive the
   * payload, never the wrapper); the cell is scrubbed at termination
   * (INV-HEAP-002), so the blocked-TSO interruption carries the same
   * single-wrapper shape on both park paths.
   */
  private static int killCrossScheduler(
      Fiber sender, Scheduler targetSched, Fiber target, Object exceptionClosure) {
    // Pinned THROWTO_SUCCESS for a dead target is timing-independent
    // success (class doc): it needs no park, no continuation, and no
    // FFI grant, exactly like the same-scheduler "dead" ack. Only a
    // live cross-scheduler kill is grant-gated below. The relaxed
    // re-read inside parkCrossSchedulerThrowTo (targetDone under the
    // target scheduler lock) still arbitrates the race where the
    // target dies after this probe.
    if (target.state == FiberState.DONE || target.faultMessage() != null) {
      return Abi.CONTINUE;
    }
    // Wave 35A: the plain-RETURN_POINT resume check is a single kind-word
    // read covering the common parked-with-continuation shape; both
    // disjuncts are pure, so the verdict matches hasResumeNext exactly
    // while skipping its two frame-identity calls on the hot path.
    Info resumeNext = sender.next;
    boolean resumeReady =
        resumeNext != null && resumeNext.kind == Abi.RETURN_POINT;
    if ((ALLOW_USER_FFI_GRANTED || Scheduler.isAllowUserFfi())
        && (resumeReady || Dispatcher.hasResumeNext(resumeNext))) {
      // D-177: an already-dead (DONE or faulted) cross-scheduler target
      // is pinned THROWTO_SUCCESS: return CONTINUE with the sender
      // unparked, exactly like same-scheduler "dead".
      boolean parked = targetSched.parkCrossSchedulerThrowTo(
          sender, target, target.wrapUserException(exceptionClosure));
      if (!parked) {
        return Abi.CONTINUE;
      }
      // Scoped pin ends with this dispatch (finally in killThread); the
      // cross-scheduler posted request carries its generation stamp.
      return Abi.BLOCK;
    }
    throw refuseArg("killThread#: cross-scheduler kill refused");
  }

  /** Cold refusal builder (See Note [Kill Cold Refusal and Cross-Scheduler Outlining]). */
  private static NullPointerException refuseNull(String what) {
    return new NullPointerException(what);
  }

  /** Cold refusal builder (See Note [Kill Cold Refusal and Cross-Scheduler Outlining]). */
  private static IllegalArgumentException refuseArg(String message) {
    return new IllegalArgumentException(message);
  }

  /** Cold refusal builder (See Note [Kill Cold Refusal and Cross-Scheduler Outlining]). */
  private static IllegalArgumentException refuseNotHolder(Object tidArg) {
    return new IllegalArgumentException(
        "killThread#: ThreadId# arg is " + tidArg.getClass().getName() + ", not a ThreadId holder");
  }

  /** Cold refusal builder (See Note [Kill Cold Refusal and Cross-Scheduler Outlining]). */
  private static IllegalArgumentException refuseUnknown(RuntimeException cause) {
    return new IllegalArgumentException(
        "killThread#: unknown thread (" + cause.getMessage() + ")", cause);
  }

  /** Cold refusal builder (See Note [Kill Cold Refusal and Cross-Scheduler Outlining]). */
  private static IllegalStateException refuseState(String message) {
    return new IllegalStateException(message);
  }

  /** Cold refusal builder (See Note [Kill Cold Refusal and Cross-Scheduler Outlining]). */
  private static IllegalStateException refuseBadSelfAck(String ack) {
    return new IllegalStateException("killThread#: unexpected self throwTo ack " + ack);
  }

  /** Cold refusal builder (See Note [Kill Cold Refusal and Cross-Scheduler Outlining]). */
  private static IllegalStateException refuseBadAck(String ack) {
    return new IllegalStateException("killThread#: unexpected throwTo ack " + ack);
  }

  /** Cold refusal builder: scheduler-unknown parties (scoped pin released by finally). */
  private static IllegalArgumentException refuseUnknownScheduler() {
    return new IllegalArgumentException("killThread#: scheduler-unknown sender or target");
  }

  /** Cold refusal builder: missing sender continuation (scoped pin released by finally). */
  private static IllegalStateException refuseMissingContinuation() {
    return new IllegalStateException(
        "killThread#: sender continuation missing (park requires ResumePoint in f.next)");
  }
}
