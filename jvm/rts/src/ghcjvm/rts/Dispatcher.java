// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * The dispatcher loop (ADR 0012 section 2).
 *
 * <p>Between two blocks is the only semantic safe point of this ABI version.
 * The Java stack below a block is this loop, {@link Code#run} and the block,
 * so its depth does not grow with Haskell recursion (section 4).
 *
 * <p>Goal 0008: at each safe point (block boundary and after {@link Abi#YIELD}),
 * at most one pending async request may be delivered when the mask permits.
 *
 * <p>W0.7: {@link Fiber#park} is the sole {@link Abi#BLOCK} entry once Goal 0023
 * migrates producers (legacy sites may still return BLOCK directly). After
 * {@code park} returns until this method returns {@link Abi#BLOCK}, the parking
 * carrier must not read or write Fiber fields (WE-1). Owner inbox drain is
 * {@link Capability#drainInbox()} at the named safe points below, never under
 * {@link RtsLock#LOCK} (WE-3 / WD-4).
 */
public final class Dispatcher {
  private Dispatcher() {}

  /**
   * Run until the fiber is done, faults, or requests exit. Returns DONE,
   * FAULT, or EXIT_REQUEST (passed directly, never rewritten). Binds the
   * fiber as the carrier's running Haskell thread for the device errno cell
   * (ADR 0015 version 3) and restores the previous binding on return; the
   * bind touches no Fiber field, so the WE-1 park window is unaffected.
   */
  public static int run(Fiber f) {
    // Wave 19 integration: dispatch observes distinct live fibers for
    // SP_SINGLE_FIBER_UNBOUNDED (see RtsSwitchPoints.noteFiberDispatched).
    // Null rides through to the legacy failure below (hook returns early).
    RtsSwitchPoints.noteFiberDispatched(f);
    Fiber prev = DeviceErrno.bindFiber(f);
    try {
      Capability cap = mountForRun(f);
      return runInner(f, cap, 0, false);
    } finally {
      // W14-2: detach from capability scratch, saving the live prefix into
      // the parked slots. Already-unmounted fibers (the BLOCK path: park
      // detached before blocker.link) and standalone fibers (private banks)
      // are untouched, so the WE-1 post-park window observes no fiber
      // mutation here.
      f.saveAndUnmount();
      DeviceErrno.unbindFiber(prev);
    }
  }

  /**
   * Bound-carrier dispatch loop entry (slot boundrun62): run {@code f} on
   * its attached bound carrier until DONE/FAULT/EXIT_REQUEST or scheduler
   * stop, returning that terminal {@link Abi} status. Fails closed before
   * any dispatch -- nulls, a calling thread that is not the task's bound
   * carrier, a fiber that is not the task's bound fiber, an unbound
   * fiber, or a fiber without a scheduler all refuse without mutation:
   * there is no flag-only proof and no unbound fallback. The loop itself
   * (exactly-once claim, bound-only dequeue, marker/fault/finish arms) is
   * {@code Scheduler.runBoundTask}; a second entry on the same task
   * refuses there, so the bound action runs exactly once.
   */
  public static int runBoundCarrier(Fiber f, BoundTask task) {
    if (f == null) {
      throw new NullPointerException("Dispatcher.runBoundCarrier fiber");
    }
    if (task == null) {
      throw new NullPointerException("Dispatcher.runBoundCarrier task");
    }
    if (Thread.currentThread() != task.boundCarrier()) {
      throw new IllegalStateException("Dispatcher.runBoundCarrier: not the bound carrier");
    }
    if (f != task.boundFiber()) {
      throw new IllegalStateException("Dispatcher.runBoundCarrier: fiber is not the bound fiber");
    }
    if (!f.osBound) {
      throw new IllegalStateException("Dispatcher.runBoundCarrier: fiber is not OS-bound");
    }
    Scheduler s = f.scheduler;
    if (s == null) {
      throw new IllegalStateException("Dispatcher.runBoundCarrier: fiber has no scheduler");
    }
    return s.runBoundTask(task);
  }

  /**
   * Bind a scheduled fiber to its capability's scratch before dispatch
   * (W14-2). Resolves the capability from the fiber's scheduler and {@code
   * capId} and restores the parked live prefix; standalone fibers (private
   * banks, used by direct unit tests without a capability) skip mounting
   * entirely. Re-entry on the already-mounted scratch is a no-op.
   *
   * @return the capability the fiber mounted on, or null for standalone
   *     fibers (which never unmount). The BLOCK arm remounts this same
   *     scratch when an async delivery unparks the fiber mid-dispatch.
   */
  private static Capability mountForRun(Fiber f) {
    if (!f.scheduled) {
      return null;
    }
    Scheduler s = f.scheduler;
    if (s == null) {
      throw new IllegalStateException("scheduled fiber without a scheduler cannot mount");
    }
    int id = f.capId;
    // w290-e04: one list load for the bounds check and the lookup (the
    // single-step dispatch path pays this per hop; identical verdicts and
    // identical fault for an out-of-range capId).
    java.util.List<Capability> caps = s.caps;
    if (id < 0 || id >= caps.size()) {
      throw new IllegalStateException("scheduled fiber capId " + id + " names no live capability");
    }
    Capability cap = caps.get(id);
    f.mount(cap);
    return cap;
  }

  /**
   * Cold null-{@code next} fault for the dispatch loop (WO-W29AR): the two
   * block-entry sites shared one inline fault construction; outlining keeps
   * the hot {@code runInner} smaller for C2. The exit-flush plus fault are
   * exactly the replaced sequence.
   */
  private static int faultNullNext(Fiber f) {
    AllocationCounterOps.exitNurseryBuffering(f);
    return f.fault("null f.next");
  }

  /*
   * Note [RunInner Cold-Arm Extraction]: the five helpers below carry the
   * slow-path outer arms of {@link #runInner} (RETURN, YIELD, ENTER, the
   * parked BLOCK remainder, and the CONTINUE-arm slow fallback). Perf
   * lever 2 (C2 {@code FreqInlineSize} audit) showed the 1411-byte
   * {@code runInner} exhausting C2's inline budget, so even small hot
   * callees ({@code unwindRaise}, {@code unwindThunkUpdates}, {@code
   * pollAsync}, {@code refreshPollFlags}) were refused inside the hottest
   * loop; moving the slow arms out frees that budget with zero hot-path
   * cost (every extracted arm already did locks, queues, parks, or fault
   * construction).
   *
   * <p>Control-flow convention: an arm ends with either "continue the loop
   * with this status" or "return this status from {@code runInner}". All
   * {@link Abi} statuses are small non-negative values (0..10), so a helper
   * returns the loop status directly for continue, and the loop status
   * OR'd with {@link #ARM_EXIT_BIT} for return; the single call-site shape
   * below decodes both. The CONTINUE-arm slow fallback adds one outcome:
   * {@link Integer#MIN_VALUE} means "clean, fall through to the block
   * entry" (the exact fall-through the inline sequence had).
   */
  /** Flag OR'd into an arm-helper result meaning "return, don't continue". */
  private static final int ARM_EXIT_BIT = 1 << 30;

  /** RETURN outer arm (slow path only: the fast loop handles hot returns inline). */
  private static int runReturnArm(Fiber f) {
    f.next = unwindThunkUpdates(f);
    if (f.next == null) {
      AllocationCounterOps.exitNurseryBuffering(f);
      return Abi.FAULT | ARM_EXIT_BIT;
    }
    return f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  /** YIELD outer arm: timeslice/fuel yield with safe-point drain and poll. */
  private static int runYieldArm(Fiber f, Capability cap) {
    // The scheduler of this version resumes the same fiber, unless the
    // fiber has asked to return the capability (Goal 0009).
    f.yields++;
    f.resetFuel();
    if (f.yieldToScheduler) {
      AllocationCounterOps.exitNurseryBuffering(f);
      return Abi.YIELD | ARM_EXIT_BIT;
    }
    drainAtSafePoint(f, cap);
    if (f.checking && f.next != null) {
      int bad = faultLiveExtentIfBad(f, f.next);
      if (bad != Integer.MIN_VALUE) {
        return bad | ARM_EXIT_BIT;
      }
    }
    int delivered = pollAsync(f, "yield");
    return delivered >= 0 ? delivered : Abi.CONTINUE;
  }

  /** ENTER outer arm (slow path only: the fast loop handles hot enters inline). */
  private static int runEnterArm(Fiber f) {
    // D-168: every continuation-producing arm yields when the fuel is
    // spent, exactly like the fast loop above. f.next is always
    // installed first, so a YIELD resume re-enters from valid state.
    Object target = f.r[0];
    if (target instanceof Con || target instanceof Pap) {
      f.next = unwindThunkUpdates(f);
      if (f.next == null) {
        AllocationCounterOps.exitNurseryBuffering(f);
        return Abi.FAULT | ARM_EXIT_BIT;
      }
      return f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
    } else if (target instanceof Thunk thunk) {
      // W12-4: buffer charges while entering a thunk.
      AllocationCounterOps.enterNurseryBuffering(f);
      int status = thunk.enter(f);
      if (status == Abi.CONTINUE) {
        return f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
      } else if (status == Abi.RETURN) {
        f.next = unwindThunkUpdates(f);
        if (f.next == null) {
          AllocationCounterOps.exitNurseryBuffering(f);
          return Abi.FAULT | ARM_EXIT_BIT;
        }
        return f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
      }
      return status;
    } else if (target instanceof ApStack ap) {
      f.next = ap.entry();
      return f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
    } else {
      AllocationCounterOps.exitNurseryBuffering(f);
      return f.fault("ENTER of non-closure: "
          + (target == null ? "null" : target.getClass().getName())) | ARM_EXIT_BIT;
    }
  }

  /**
   * BLOCK outer-arm remainder after the chained fast return declines (slow
   * path only: park handling with safe-point drain and poll). The WE-1
   * contract is unchanged: after {@link Fiber#park} this arm never mutates
   * wait-state fields on the parking carrier; the remount below touches only
   * the entry scratch, exactly like the inline sequence.
   */
  private static int runBlockParkSlow(Fiber f, Capability cap) {
    drainAtSafePoint(f, cap);
    if (f.checking && f.waitToken != null && !hasResumeNext(f.next)) {
      return f.fault("BLOCK after park without ResumePoint in f.next (RC-2)") | ARM_EXIT_BIT;
    }
    int delivered = pollAsync(f, "block-wait");
    if (delivered >= 0) {
      // W14-5: the fiber did NOT stay parked — the async cancel
      // detached the wait (REMOVED), so the loop continues on this
      // carrier. Fiber.park already unmounted the fiber (detached
      // before blocker.link, WE-1), so remount the entry scratch and
      // re-enter nursery buffering before the next iteration:
      // handler install and handler bodies touch f.r/f.w, which are
      // zero-length while unmounted (AIOOBE). Standalone fibers never
      // unmount (cap == null); a fiber that stays parked returns BLOCK
      // below with saveAndUnmount a no-op at run exit (WE-1).
      if (cap != null) {
        f.mount(cap);
      }
      AllocationCounterOps.enterNurseryBuffering(f);
      return delivered;
    }
    // Scheduler resumes it; this run returns BLOCK without rewriting f.next.
    return Abi.BLOCK | ARM_EXIT_BIT;
  }

  /**
   * CONTINUE-arm slow fallback (slow path only: checking mode, or the fast
   * loop exited with a pending poll word). Returns {@link Integer#MIN_VALUE}
   * when clean (the caller falls through to the block entry, exactly like
   * the inline sequence), otherwise the loop status to continue with or the
   * exit status OR'd with {@link #ARM_EXIT_BIT}.
   */
  private static int runContinueSlowPath(Fiber f, Capability cap) {
    if (f.checking && f.next != null) {
      int bad = faultLiveExtentIfBad(f, f.next);
      if (bad != Integer.MIN_VALUE) {
        return bad | ARM_EXIT_BIT;
      }
    }
    int delivered = pollAsync(f, "block");
    if (delivered >= 0) {
      return delivered;
    }
    Info i = f.next;
    if (i == null) {
      return faultNullNext(f) | ARM_EXIT_BIT;
    }
    // W12-4: buffer charges while running Haskell code.
    AllocationCounterOps.enterNurseryBuffering(f);
    // Wave 22A (ISO-02a): same re-arm as the fast loop above
    // (fallback block entry). w290-e04: guarded store -- blocks that used
    // no bounded tail link still hold the full budget, and re-storing the
    // same value paid a write to the capability line per block entry.
    if (cap != null && cap.tailBudget != Capability.TAIL_BUDGET) {
      cap.tailBudget = Capability.TAIL_BUDGET;
    }
    int status = i.code.run(i.label, f);
    if (status == Abi.CONTINUE && f.fuel <= 0) {
      return Abi.YIELD;
    }
    return status;
  }

  /**
   * Cold checking-mode live-extent fault for the dispatch loop (WO-W29AR):
   * the two block-entry {@code checking} sites shared one inline violation
   * construction; outlining keeps the hot {@code runInner} smaller for C2.
   * Returns {@link Integer#MIN_VALUE} when the extent is clean (the caller
   * continues), otherwise the fault status. The exit-flush plus fault are
   * exactly the replaced sequence.
   */
  private static int faultLiveExtentIfBad(Fiber f, Info next) {
    String violation = f.liveExtentViolation(next);
    if (violation != null) {
      AllocationCounterOps.exitNurseryBuffering(f);
      return f.fault("live extent: " + violation);
    }
    return Integer.MIN_VALUE;
  }

  /**
   * Chained-batch dispatch entry (Slot 7 slice D): one hop of {@link
   * Scheduler#runFastDispatchBatch} without the per-hop {@link
   * DeviceErrno} bind/unbind. The batch pins the carrier errno cell once
   * ({@link DeviceErrno#pinCarrierCell}) and publishes each hop's fiber
   * with one store ({@link DeviceErrno#pinnedSetBound}) before the call,
   * restoring the previous binding once after the batch; per-hop
   * correctness is identical to {@link #run} (the bound fiber is the
   * running fiber during every block). Mounting, the dispatch itself, and
   * {@link Fiber#saveAndUnmount} on exit match {@link #run} exactly; only
   * the errno bracket and the loop entry/fast-return below differ.
   *
   * @param cap the capability the batch dequeued {@code f} from (its
   *     scheduler scratch). When it names the fiber's own capability the
   *     fiber mounts directly without the scheduler walk; any other shape
   *     (including standalone fibers) falls back to {@link #mountForRun},
   *     exactly like {@link #run}.
   */
  public static int runChained(Fiber f, Capability cap) {
    RtsSwitchPoints.noteFiberDispatched(f);
    Capability mount;
    // w290-e04: fused mount-resolution probe. The chained batch dequeued
    // {@code f} from {@code cap}, so this is the steady-state hop shape on
    // every ring transfer; it previously reloaded {@code f.scheduler}
    // three times and re-walked {@code caps.size()} + {@code caps.get}
    // before mounting the very capability the caller handed in. One
    // scheduler load, one list load, one bounds check, one get: identical
    // accept shape (scheduled, in-range, {@code caps.get(capId) == cap}),
    // identical fallback to {@link #mountForRun} for every other shape
    // (standalone, null/mismatched cap, missing scheduler), so mounting
    // and the WE-1 park window are unchanged (INV-STACK-001..003,
    // INV-RTS-001).
    Scheduler s = cap != null && f.scheduled ? f.scheduler : null;
    java.util.List<Capability> caps = s != null ? s.caps : null;
    int id = f.capId;
    if (caps != null && id >= 0 && id < caps.size() && caps.get(id) == cap) {
      f.mount(cap);
      mount = cap;
    } else if (!f.scheduled) {
      mount = null;
    } else {
      mount = mountForRun(f);
    }
    try {
      // A clean fiber (empty poll word: no inbox, async, limit, skip,
      // queued, or debug leg pending) skips the loop-top throttle drain:
      // the batch chained only with an empty inbox and re-verifies per hop,
      // and the in-loop inboxPending legs still catch a mid-hop post.
      return runInner(f, mount, f.pollFlags == 0 ? 1 : 0, true);
    } finally {
      f.saveAndUnmount();
    }
  }

  /**
   * Note [RunInner Safe-Point Cost Ladder]: the per-block costs in the loop
   * below are each pinned to a semantic requirement, so the audit keeps them
   * all. The {@code inboxPending} volatile stands for asynchronous delivery
   * (INV-RTS-002: a foreign post must surface at the next block boundary,
   * bounded by the 1024-tick throttle); the {@code pollFlags} word folds the
   * five interrupt/inbox/yield legs into one summary read; {@code
   * enterNurseryBuffering} is an idempotent null-check plus flag write (no
   * handle probe while active); the {@code tailBudget} re-arm bounds direct
   * tail nesting (INV-STACK-004); and the checking-mode extent fault plus
   * the null-next fault stay outlined so the hot loop stays small for C2.
   * No unique live Haskell state sits only in Java locals across any of
   * these reads: every leg re-reads fiber/capability state at a semantic
   * safe point (INV-STACK-001..003, INV-RTS-001..004 unchanged).
   *
   * <p>The dispatch loop; {@link #run} binds the fiber around it.
   *
   * @param cap the capability scratch from {@link #mountForRun} (null for
   *     standalone fibers). The fiber is mounted on entry and stays mounted
   *     for every loop iteration: {@link Fiber#park} is the only in-loop
   *     unmount, and the BLOCK arm below remounts before continuing after a
   *     delivery. Every other arm (CONTINUE/YIELD/ENTER/RETURN/RAISE/DONE/
   *     FAULT/EXIT_REQUEST) never unmounts, so no other arm needs a remount.
   * @param tickInit the loop throttle counter entry value ({@code 0} from
   *     {@link #run}; {@code 1} from {@link #runChained} when the fiber is
   *     clean, so the first CONTINUE iteration skips the throttle drain and
   *     relies on the inboxPending leg, exactly as every later tick does).
   * @param chained true from {@link #runChained}: enables the BLOCK-arm
   *     fast return below. False from {@link #run}: the arm is
   *     verdict-identical to the pre-slice shape.
   */
  private static int runInner(Fiber f, Capability cap, int tickInit, boolean chained) {
    // W12-4: nursery buffering is active while the fiber is owned and
    // executing in this loop; charges buffer until a safe-point flush.
    AllocationCounterOps.enterNurseryBuffering(f);
    // Wave 19 Track 4: sync the poll summary word at dispatch entry (covers
    // standalone fibers that never mount, plus any owner-local mutation
    // since the last refresh). Wave 29BD: the scheduled mount in
    // mountForRun already refreshed on this thread with no interleaving
    // mutation since (foreign posts update the word directly via
    // markInboxPending, which the loop below observes); refresh here only
    // for standalone fibers that never mount. Same resulting word.
    if (cap == null) {
      f.refreshPollFlags();
    }
    // W1.6 DO-2: raise gate at Dispatcher.run entry — committed raise before
    // any CONTINUE body / new delivery decision.
    int status = f.deliveringAsync ? Abi.RAISE : Abi.CONTINUE;
    int tick = tickInit;
    while (true) {
      switch (status) {
        case Abi.CONTINUE -> {
          // W12-4: re-enter buffering before any CONTINUE body (YIELD/RAISE
          // resumes re-arm here; idempotent while already active).
          // w294-e03: guarded re-arm, same shape as the fast-loop entries
          // below -- the callee's first act is this exact flag test, so
          // steady bounces pay one field read instead of a static call
          // per outer-arm bounce (ring/STM retry resumes).
          if (!f.nurseryBufferingActive) {
            AllocationCounterOps.enterNurseryBuffering(f);
          }
          // O2-3: drain before READY→RUNNING so an applyWake cannot leave READY
          // across the rest of this dispatch iteration (park would throw).
          // W3-5b: a raised inboxPending drains on the next block boundary
          // instead of waiting for the 1024-tick throttle.
          if (!FAST_RUNTIME || ((tick++ & 1023) == 0) || inboxPending(f, cap)) {
            drainAtSafePoint(f, cap);
          }
          // Inbox drain may commit deliveringAsync on the running fiber; re-check
          // before READY→RUNNING / f.next (DO-2 companion to pollAsync gate).
          if (f.deliveringAsync) {
            status = Abi.RAISE;
            continue;
          }
          // READY → RUNNING at dispatch entry (owner-only; F7R-1). Leaves
          // BLOCKED alone so a LOST-deferred fiber can still run its body.
          if (f.state == FiberState.READY) {
            f.state = FiberState.RUNNING;
          }
          if (FAST_RUNTIME && !f.checking) {
            // Wave 19 Track 4: the five per-return interrupt/inbox/yield
            // legs fold into the single summary-word check; the inbox leg
            // stays fresh through the mounted capability (foreign posts
            // refresh the word, and the periodic drain below re-syncs).
            // Wave 30C: a bare SKIP summary means the previous block was a
            // catch# handler install with no inbox, delivery, limit, or
            // queued work pending: consume the one-shot skip locally
            // instead of bouncing through the locked pollAsync path. The
            // refresh (never a raw word clear) keeps a concurrent foreign
            // inbox post visible. Any other bit present (notably QUEUED)
            // means a real block boundary still owns the skip, so
            // pollAsync below consumes it for exactly that boundary.
            if (f.pollFlags == Fiber.POLL_SKIP_BIT) {
              f.skipAsyncPoll = false;
              f.refreshPollFlags();
            }
            while (f.pollFlags == 0) {
              // W3-5b: same pending-inbox fast drain as the outer arm; the
              // volatile read replaces a queue poll on the empty fast path.
              if ((tick++ & 1023) == 0 || inboxPending(f, cap)) {
                drainAtSafePoint(f, cap);
                if (f.deliveringAsync) {
                  status = Abi.RAISE;
                  break;
                }
                if (f.state == FiberState.READY) {
                  f.state = FiberState.RUNNING;
                }
              }
              Info next = f.next;
              if (next == null) {
                return faultNullNext(f);
              }
              // W12-4: buffer charges while running Haskell code. Guarded
              // re-arm: the outer CONTINUE arm already entered buffering for
              // this tenure, so steady bounces pay one field read, not a
              // call; a block that deactivated (park flush) re-enters here.
              if (!f.nurseryBufferingActive) {
                AllocationCounterOps.enterNurseryBuffering(f);
              }
              // Wave 22A (ISO-02a): re-arm the direct tail-call budget. Every
              // block entry starts a fresh excursion of at most TAIL_BUDGET
              // nested $direct tail frames (covers both the bounce path and
              // plain iteration). w290-e04: guarded store (same shape as
              // the slow fallback): when the previous block consumed no
              // tail link the budget still reads TAIL_BUDGET and the
              // re-arm store is skipped; any consumed/foreign value still
              // rearms to exactly TAIL_BUDGET before the block runs, so
              // the INV-STACK-004 bound is identical.
              if (cap != null && cap.tailBudget != Capability.TAIL_BUDGET) {
                cap.tailBudget = Capability.TAIL_BUDGET;
              }
              status = next.code.run(next.label, f);
              if (status == Abi.CONTINUE) {
                if (f.fuel <= 0) {
                  status = Abi.YIELD;
                  break;
                }
                continue;
              }
              if (status == Abi.ENTER) {
                Object target = f.r[0];
                if (target instanceof Con || target instanceof Pap) {
                  Info top = unwindThunkUpdates(f);
                  if (top == null) {
                    AllocationCounterOps.exitNurseryBuffering(f);
                    return Abi.FAULT;
                  }
                  f.next = top;
                  if (f.fuel <= 0) {
                    status = Abi.YIELD;
                    break;
                  }
                  continue;
                } else if (target instanceof Thunk thunk) {
                  // W12-4: buffer charges while running Haskell code
                  // (guarded re-arm, same shape as the block entry above).
                  if (!f.nurseryBufferingActive) {
                    AllocationCounterOps.enterNurseryBuffering(f);
                  }
                  status = thunk.enter(f);
                  if (status == Abi.CONTINUE) {
                    if (f.fuel <= 0) {
                      status = Abi.YIELD;
                      break;
                    }
                    continue;
                  }
                  if (status == Abi.RETURN) {
                    Info top = unwindThunkUpdates(f);
                    if (top == null) {
                      AllocationCounterOps.exitNurseryBuffering(f);
                      return Abi.FAULT;
                    }
                    f.next = top;
                    if (f.fuel <= 0) {
                      status = Abi.YIELD;
                      break;
                    }
                    status = Abi.CONTINUE;
                    continue;
                  }
                }
              } else if (status == Abi.RETURN) {
                Info top = unwindThunkUpdates(f);
                if (top == null) {
                  AllocationCounterOps.exitNurseryBuffering(f);
                  return Abi.FAULT;
                }
                f.next = top;
                if (f.fuel <= 0) {
                  status = Abi.YIELD;
                  break;
                }
                status = Abi.CONTINUE;
                continue;
              } else if (status == Abi.RAISE) {
                // Wave 32B slice 4a: tight local raise unwind without leaving
                // the fast loop. A handler install (CONTINUE) with a clean
                // poll word resumes inline; anything else (BLOCK/FAULT/DONE
                // or a newly-raised poll word) breaks to the outer switch.
                // Wave 32D: loop over RAISE so chained re-raises (STM_RETRY
                // past direct catches, nested compiled catches) stay in the
                // fast loop; the loop stops on spent fuel, a real poll word,
                // or an async delivery, exactly like the outer switch would.
                while (status == Abi.RAISE) {
                  if (f.fuel <= 0
                      || (f.pollFlags != 0 && f.pollFlags != Fiber.POLL_SKIP_BIT)
                      || f.deliveringAsync) {
                    break;
                  }
                  status = unwindRaise(f);
                }
                if (status == Abi.CONTINUE) {
                  if (f.pollFlags == Fiber.POLL_SKIP_BIT) {
                    f.skipAsyncPoll = false;
                    f.refreshPollFlags();
                  }
                  if (f.pollFlags == 0) {
                    if (f.fuel <= 0) {
                      status = Abi.YIELD;
                      break;
                    }
                    continue;
                  }
                } else if (status == Abi.RETURN) {
                  // Wave 32D: a catching handler completed synchronously via
                  // Apply.applyRefVoid — resume through update frames inline,
                  // exactly like the fast-loop RETURN arm.
                  Info top = unwindThunkUpdates(f);
                  if (top == null) {
                    AllocationCounterOps.exitNurseryBuffering(f);
                    return Abi.FAULT;
                  }
                  f.next = top;
                  if (f.fuel <= 0) {
                    status = Abi.YIELD;
                    break;
                  }
                  if (f.pollFlags == 0) {
                    status = Abi.CONTINUE;
                    continue;
                  }
                }
              }
              break;
            }
            if (status != Abi.CONTINUE) {
              continue;
            }
          }
          // Perf lever 2: slow fallback lives in runContinueSlowPath;
          // MIN_VALUE falls through to the block entry below, exactly
          // like the inline sequence.
          int slow = runContinueSlowPath(f, cap);
          if (slow != Integer.MIN_VALUE) {
            if ((slow & ARM_EXIT_BIT) != 0) {
              return slow & ~ARM_EXIT_BIT;
            }
            status = slow;
            continue;
          }
          // MIN_VALUE from the helper proves f.next non-null (it faulted
          // otherwise); no safepoint ran between, so no re-check is owed.
          Info i = f.next;
          // W12-4: buffer charges while running Haskell code.
          // w294-e03: guarded re-arm (see the outer CONTINUE arm above).
          if (!f.nurseryBufferingActive) {
            AllocationCounterOps.enterNurseryBuffering(f);
          }
          // Wave 22A (ISO-02a): same re-arm as the fast loop above
          // (fallback block entry). w290-e04: guarded store, as above.
          if (cap != null && cap.tailBudget != Capability.TAIL_BUDGET) {
            cap.tailBudget = Capability.TAIL_BUDGET;
          }
          status = i.code.run(i.label, f);
          if (status == Abi.CONTINUE && f.fuel <= 0) {
            status = Abi.YIELD;
          }
        }
        case Abi.RETURN -> {
          // Perf lever 2: slow-path arm lives in runReturnArm (the fast
          // loop handles hot returns inline); see Note [RunInner
          // Cold-Arm Extraction] for the exit-bit convention.
          int arm = runReturnArm(f);
          if ((arm & ARM_EXIT_BIT) != 0) {
            return arm & ~ARM_EXIT_BIT;
          }
          status = arm;
        }
        case Abi.YIELD -> {
          // Perf lever 2: slow-path arm lives in runYieldArm.
          int arm = runYieldArm(f, cap);
          if ((arm & ARM_EXIT_BIT) != 0) {
            return arm & ~ARM_EXIT_BIT;
          }
          status = arm;
        }
        case Abi.ENTER -> {
          // Perf lever 2: slow-path arm lives in runEnterArm.
          int arm = runEnterArm(f);
          if ((arm & ARM_EXIT_BIT) != 0) {
            return arm & ~ARM_EXIT_BIT;
          }
          status = arm;
        }
        case Abi.BLOCK -> {
          // Fiber parked. After Fiber.park, this arm must not mutate wait-state
          // fields on the parking carrier (WE-1). pollAsync may deliver async.
          // Slot 7D chained fast return: the batch verified an empty inbox
          // and no owed weak pass before chaining (and re-verifies per hop),
          // so when the fiber is clean (empty poll word, still no inbox), no
          // throwTo was ever queued process-wide, and the debug gate is
          // disarmed, the drain + poll below are provably no-ops: the drain
          // polls an empty queue, and the poll observes no delivering, limit,
          // skip, queued, or debug leg and an empty async harness (the park
          // already flushed nursery charges, so the locked poll's flush is a
          // no-op too). The RC-2 checking shape is preserved: a checking
          // fault still falls through to the exact arm below. The only
          // DapRuntimeGate gate is isArmedFast (no isArmed exists).
          if (chained
              && f.pollFlags == 0
              && !inboxPending(f, cap)
              && RtsSwitchPoints.isNoAsyncThrow()
              && !DapRuntimeGate.isArmedFast()
              && (!f.checking || f.waitToken == null || hasResumeNext(f.next))) {
            return Abi.BLOCK;
          }
          // Perf lever 2: parked remainder lives in runBlockParkSlow.
          int arm = runBlockParkSlow(f, cap);
          if ((arm & ARM_EXIT_BIT) != 0) {
            return arm & ~ARM_EXIT_BIT;
          }
          status = arm;
        }
        case Abi.DONE -> {
          // Note [D-014t DONE-Terminal Drain]: the DONE arm never drains
          // the owner inbox here, in either runtime mode. The body has
          // returned DONE, so the fiber is logically terminal even though
          // the owner has not published DONE yet; draining here would meet
          // a still-RUNNING fiber and deliver a throwTo that the
          // post-publish owner drain (Scheduler.runOneFinishSlow, which
          // publishes DONE BEFORE draining) meets as DONE and releases as
          // dead. With no catch frame installed that premature delivery
          // unwinds to Fiber.uncaught, a spurious 'uncaught user' fault
          // visible only under the fast runtime (D-014t: the default mode
          // records none, with identical step/runq outcomes). The retired
          // D-102 "must raise" intent for this window is exactly that
          // divergence; D-129/EXIT_REQUEST never drained here either.
          // INV-RTS-002 is intact: every live safe point still drains;
          // DONE is a terminal boundary, not a delivery point.
          // W12-4: terminal non-BLOCK return — flush and deactivate.
          // (BLOCK above is intentionally untouched: WE-1, park already exited.)
          AllocationCounterOps.exitNurseryBuffering(f);
          return Abi.DONE;
        }
        case Abi.FAULT -> {
          // W12-4: terminal non-BLOCK return — flush and deactivate.
          AllocationCounterOps.exitNurseryBuffering(f);
          return Abi.FAULT;
        }
        case Abi.EXIT_REQUEST -> {
          // W12-4: terminal non-BLOCK return — flush and deactivate.
          AllocationCounterOps.exitNurseryBuffering(f);
          return Abi.EXIT_REQUEST;
        }
        case Abi.RAISE -> {
          // WT-7-5: tight local unwind loop (see unwindRaise). The old shape
          // bounced through this outer switch plus one virtual unwind call
          // per non-catching frame; the loop below stays local until a
          // handler installs or the unwind terminates the fiber.
          status = unwindRaise(f);
          continue;
        }
        default -> {
          AllocationCounterOps.exitNurseryBuffering(f);
          return f.fault("status " + status + " is not implemented by this ABI version");
        }
      }
    }
  }

  /**
   * Tight synchronous {@link Abi#RAISE} unwind (WT-7-5).
   *
   * <p>Stays in this loop until the unwind resolves: a custom frame installs
   * a handler ({@link Abi#CONTINUE}), the stack empties ({@link
   * Fiber#uncaught}), an async delivery commits ({@link AsyncUnwind}), or a
   * custom frame parks or faults ({@link Abi#BLOCK}/{@link Abi#FAULT}). The
   * per-frame checks are identical to the old outer-switch arm: the async
   * gate first, then the empty-stack stop condition, then one frame step.
   *
   * <p>Frames using the default {@link Code#unwind} (ordinary generated
   * {@code RETURN_POINT} blocks, which never override it) are popped inline
   * via {@link Fiber#popFrame}: the net stack and clearing effects are
   * exactly the base-class pop sequence (reference slots nulled,
   * INV-HEAP-002), only the per-frame virtual call is gone. Frames with a
   * custom override ({@code ThunkUpdate}, {@code CatchFrame}, {@code
   * MaskFrame}, {@code UnderflowFrame}, {@code Stop}, STM frames, apply
   * frames, ...) run their override directly and stay in this loop while
   * they keep raising. Fuel/step accounting is unchanged: this arm never
   * consumed fuel per frame.
   */
  private static int unwindRaise(Fiber f) {
    while (true) {
      if (f.deliveringAsync) {
        return AsyncUnwind.run(f);
      }
      // Direct depth read: same verdict as stackDepthRefs()==0 (both lanes
      // are non-negative), one add instead of a call per unwound frame.
      if (f.committedR + f.rsp == 0) {
        return f.uncaught();
      }
      // Raw top slot first: the MaskFrame identity check (the common custom
      // unwind) needs no checkcast; only the default/custom split casts.
      Object topObj = f.rs[f.rsp - 1];
      // Wave 30C: inline the two-instruction MaskFrame restore (the most
      // common custom unwind on catch-heavy paths) instead of a ClassValue
      // lookup plus a virtual unwind call. Net stack/clearing effects are
      // exactly MaskFrame.unwind's.
      if (topObj == MaskFrame.frame()) {
        f.popR();
        f.mask = (int) f.popW();
        continue;
      }
      Info top = (Info) topObj;
      if (isDefaultUnwind(top.code)) {
        f.popFrame(top);
        continue;
      }
      int status = top.code.unwind(f);
      if (status == Abi.RAISE) {
        continue;
      }
      return status;
    }
  }

  /**
   * Whether {@code code} uses the base {@link Code#unwind} pop-and-raise
   * (true) or overrides it (false). Probed once per class via the method's
   * declaring class and cached in a {@link ClassValue}, so generated frames
   * pay one direct lookup per unwind step, any future override is still
   * classified correctly, and guest class loaders stay fully GC-collectible
   * once unreachable (no strong {@code Class} keys, no eviction needed).
   * Reflection failure falls closed to custom (the virtual call runs).
   */
  private static final ClassValue<Boolean> USES_DEFAULT_UNWIND =
      new ClassValue<>() {
        @Override
        protected Boolean computeValue(Class<?> clazz) {
          try {
            return clazz.getMethod("unwind", Fiber.class).getDeclaringClass() == Code.class;
          } catch (NoSuchMethodException | SecurityException e) {
            return false;
          }
        }
      };

  /** Package-private probe for tests: classify {@code clazz} without an instance. */
  static boolean usesDefaultUnwind(Class<?> clazz) {
    return USES_DEFAULT_UNWIND.get(clazz);
  }

  private static boolean isDefaultUnwind(Code code) {
    return code.defaultUnwind;
  }

  private static Info unwindThunkUpdates(Fiber f) {
    // W35G: scalar checks first so the common no-update return costs one
    // bank load (the topInfo below) instead of a load plus a discarded
    // loop setup; the frame comparison stays exact.
    if (!FAST_RUNTIME || f.checking || f.pollFlags != 0) {
      return f.topInfo();
    }
    Info top = f.topInfo();
    if (top == ThunkUpdate.frame()) {
      Object result = f.r[0];
      do {
        // Slice 3: capture the causal attribution before the pop (same
        // helper as ThunkUpdate.run; the pop's truncation restores the
        // caller and completion emits the force event). M2: gated on
        // isEnabledFast so disabled runs never call into the telemetry.
        CausalJfrTelemetry.ForceAttribution attr = null;
        if (CausalJfrTelemetry.isEnabledFast()) {
          attr = CausalJfrTelemetry.peekForceAttribution(f);
        }
        // Wave 9-5: one checked two-slot pop per collapsed update — half
        // the stack traffic of two popRs with identical clearing,
        // underflow, and publication semantics.
        Object raw = f.popThunkUpdatee();
        if (!(raw instanceof Thunk thunk)) {
          f.fault("UPDATE frame without a Thunk");
          return null;
        }
        // S-publish: publish first (waiters wake immediately; no JFR
        // Throwable can strand a popped-but-unpublished blackhole).
        thunk.publish(result);
        if (attr != null) {
          CausalJfrTelemetry.completeForceAttribution(f, attr);
        }
        top = f.topInfo();
      } while (top == ThunkUpdate.frame());
      f.r[0] = result;
    }
    return top;
  }

  /**
   * Cap-direct leg for {@code runInner} call sites: the loop already holds
   * the mounted capability, so the per-bounce check reads its volatile bit
   * directly instead of reloading {@code f.mountedCap} (and, while
   * unmounted, re-walking the scheduler). Same bit, same verdict: during a
   * park tenure {@code cap} is still the fiber's own capability.
   * Package-private probe for tests (the {@code usesDefaultUnwind} precedent).
   */
  static boolean inboxPending(Fiber f, Capability cap) {
    return cap != null ? cap.inboxPending : inboxPending(f);
  }

  /**
   * Whether the fiber's capability has an undrained inbox (W3-5b fast path:
   * a volatile read instead of a queue poll; false when the fiber has no
   * scheduler or names no live capability).
   */
  private static boolean inboxPending(Fiber f) {
    // Wave 19 Track 4: the mounted capability short-circuits the
    // scheduler -> caps -> capability walk while mounted.
    Capability cap = f.mountedCap;
    if (cap != null) {
      return cap.inboxPending;
    }
    Scheduler s = f.scheduler;
    if (s == null) {
      return false;
    }
    int id = f.capId;
    if (id < 0 || id >= s.caps.size()) {
      return false;
    }
    return s.caps.get(id).inboxPending;
  }

  /*
   * Note [Owner-Only Inbox Drain at Safe Points]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Only the capability's bound carrier may drain its inbox: the drain
   * opens an OwnerActivity, so a bound carrier dispatching a safe
   * adjustor child on that capability must never reach it while the
   * owner holds its step activity (the java163 "owner activity owned by
   * another thread" fault, suppressed in tests only by latches that
   * hold the owner out of its step). The bound carrier instead polls
   * the running fiber's own pending async work at the same safe point;
   * the owner applies inbox messages (including throwTo enqueue) on
   * its own step cadence. Initially-unbound capability: carrier ==
   * null is not ownership for every thread -- the fiber's registered
   * bound carrier is still excluded; any other thread keeps the legacy
   * standalone-driver drain. Lock order: the carrier read is volatile;
   * the unbound probe takes RtsLock -> BoundTask monitor, the frozen
   * order. The dispatched fiber is mounted on its carrier throughout,
   * so polling its own pending queue touches no foreign stack
   * (INV-STACK-003, INV-RTS-001/002).
   */

  /** True when the current thread may drain {@code cap}'s inbox (See Note above). */
  private static boolean isInboxOwner(Fiber f, Capability cap) {
    Thread self = Thread.currentThread();
    Thread carrier = cap.carrier;
    if (carrier != null) {
      return carrier == self;
    }
    Scheduler s = f.scheduler;
    return s == null || !s.isBoundCarrierFor(f, self);
  }

  /**
   * Non-owner safe point (See Note [Owner-Only Inbox Drain at Safe
   * Points]): poll the running fiber's own pending async work, then the
   * debug gate, exactly at the point the owner drain would have run.
   * Arms that poll again afterwards observe the committed deliveringAsync
   * gate and return RAISE without re-delivering. The pollAsync result
   * is intentionally ignored here and only here: every drain arm
   * re-checks deliveringAsync or re-polls (yield, block-wait, the
   * dispatch-entry and fast-loop checks) before executing fiber code,
   * so a commit made by this poll is honoured by the arm that owns the
   * safe point — never executed past. A LOST/NOT_INTERRUPTIBLE outcome
   * returns -1 with the request retained (deferred or re-queued), which
   * is exactly the owner-drain verdict at this point.
   */
  private static void pollOwnPendingAtSafePoint(Fiber f) {
    pollAsync(f, "safe-point");
    DapRuntimeGate.onSafePointPoll(f);
  }

  /**
   * Cap-direct safe-point drain (w289-e04): the dispatch loop already
   * holds the mounted capability, so the drain skips the
   * {@code scheduler -> caps.get(capId)} walk and bounds re-checks the
   * one-arg leg pays per safe point. Quiet fast path: with a clear
   * {@code cap.inboxPending} and a disarmed debug gate there is nothing
   * to drain -- {@link Capability#drainInbox} would poll an empty queue
   * (fast runtime) and {@link DapRuntimeGate#onSafePointPoll} returns at
   * its {@code isArmedFast} gate -- so only the poll-word re-sync runs,
   * preserving the owner-local legs (skip/limit/queued) a serial block
   * may have changed since the last refresh. A post still inside
   * {@code PendingInbox.raised()} (queued, flag not yet stored) is the
   * same timing window the queue poll already races; it surfaces at the
   * next block boundary through the raised flag (INV-RTS-002, bounded
   * by the 1024-tick throttle). Null cap (standalone fiber) delegates
   * to the exact one-arg walk.
   */
  static void drainAtSafePoint(Fiber f, Capability cap) {
    if (cap == null) {
      drainAtSafePoint(f);
      return;
    }
    if (!isInboxOwner(f, cap)) {
      pollOwnPendingAtSafePoint(f);
      return;
    }
    if (FAST_RUNTIME && !cap.inboxPending && !DapRuntimeGate.isArmedFast()) {
      f.refreshPollFlags();
      return;
    }
    cap.drainInbox();
    f.refreshPollFlags();
    DapRuntimeGate.onSafePointPoll(f);
  }

  /**
   * Capability inbox drain at a named safe point (WE-3). No-op when the fiber
   * has no scheduler; body stays empty until Goal 0023.
   *
   * <p>P7-1: every drain also polls the {@link DapRuntimeGate} debug gate.
   * While disarmed that poll is one constant-folded check plus a return
   * (zero overhead, including inside the {@code pollFlags == 0} fast loop's
   * periodic drain); while armed and stepping/trapped, the installed debug
   * listener fires here, at an existing semantic safe point (INV-RTS-002).
   */
  static void drainAtSafePoint(Fiber f) {
    Scheduler s = f.scheduler;
    if (s == null) {
      // Wave 19 Track 4: keep the poll word synced even with no scheduler.
      drainStandalone(f);
      return;
    }
    int id = f.capId;
    if (id < 0 || id >= s.caps.size()) {
      // Wave 19 Track 4: keep the poll word synced on a dead capability.
      drainStandalone(f);
      return;
    }
    Capability cap = s.caps.get(id);
    if (!isInboxOwner(f, cap)) {
      pollOwnPendingAtSafePoint(f);
      return;
    }
    cap.drainInbox();
    // Wave 19 Track 4: the drain may have cleared the inbox bit and applied
    // messages that queue async work; re-sync the summary word here so the
    // hot check observes the post-drain state without a second walk.
    f.refreshPollFlags();
    DapRuntimeGate.onSafePointPoll(f);
  }

  /*
   * Note [Drain Cold-Arm Extraction]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The two scheduler-less/dead-capability arms of `drainAtSafePoint`
   * shared one inline sync sequence; outlining keeps the hot drain small
   * for C2. The hot arm (live capability: queue drain plus poll-word
   * re-sync) stays inline. Verdicts and poll ordering are unchanged: the
   * helper is exactly the replaced sequence.
   */

  /**
   * Cold scheduler-less/dead-capability leg of {@link #drainAtSafePoint}
   * (See Note [Drain Cold-Arm Extraction]).
   */
  private static void drainStandalone(Fiber f) {
    f.refreshPollFlags();
    DapRuntimeGate.onSafePointPoll(f);
  }

  /**
   * True when {@code next} can serve as an RC-2 resume descriptor: runtime
   * {@link ReEnter} or a compiler {@link Abi#RETURN_POINT} with non-null code.
   * Ordinary {@link Abi#FUNCTION} Infos are never resume currency (freeze §3.1).
   */
  static boolean hasResumeNext(Info next) {
    if (next == null || next.code == null) {
      return false;
    }
    return ReEnter.isReEnter(next)
        || ContinueResume.isContinueResume(next)
        || next.kind == Abi.RETURN_POINT;
  }

  /**
   * Async delivery at a semantic safe point (Goal 0008 / WE-5 / F7-4).
   *
   * <ul>
   *   <li>{@link CancelResult#REMOVED} (won) — raise now
   *   <li>{@link CancelResult#LOST} — queue for the <em>next</em> safe point;
   *       wait not undone
   *   <li>{@link CancelResult#NOT_INTERRUPTIBLE} — leave the request pending;
   *       no unwind
   * </ul>
   *
   * <p>Returns RAISE when delivered, else -1. Never uses Java interruption.
   */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * Every {@link Fiber#pollFlags} bit except the inbox drain hint
   * (w291-e03): delivering, limit, skip, queued, and debug legs. All
   * operands are compile-time constants, so the mask folds to one
   * immediate in {@link #pollAsync}.
   */
  private static final int POLL_ASYNC_BITS =
      Fiber.POLL_DELIVERING_BIT
          | Fiber.POLL_LIMIT_BIT
          | Fiber.POLL_SKIP_BIT
          | Fiber.POLL_QUEUED_BIT
          | Fiber.POLL_DEBUG_BIT;

  static int pollAsync(Fiber f, String site) {
    // Wave 19 Track 4: the five per-return legs fold into the summary word;
    // slow paths re-sync it afterwards so the hot check stays exact.
    if (FAST_RUNTIME) {
      if (f.pollFlags == 0) {
        return -1;
      }
      // Wave 30C: the skip one-shot short-circuits here exactly as the
      // locked path would (skip consumed, word re-synced, no delivery),
      // without the global lock or the allocation flush, whenever no
      // in-flight delivery or enabled limit could need the full path.
      if (f.skipAsyncPoll && !f.deliveringAsync && !f.allocLimitEnabled) {
        f.skipAsyncPoll = false;
        f.refreshPollFlags();
        return -1;
      }
      // w291-e03: inbox-only poll word declines unlocked. The inbox bit
      // is a drain hint, not async work: {@code pollAsyncLocked} never
      // consumes it (the safe-point drain does, and refreshes the word
      // afterwards), so when no async-summary bit is set and the three
      // field legs the locked path reads first (deliveringAsync,
      // the flush-before-read alloc limit, skipAsyncPoll) are all
      // clear, the locked section provably returns -1 exactly like the
      // pollFlags == 0 leg above (whose word-trust this extends from
      // "no bits" to "no async bits": a foreign enqueueAsync refreshes
      // the queued bit synchronously, and a committed delivery sets
      // deliveringAsync, which the field check here reads directly).
      // Saves one RtsLock.LOCK acquisition per BLOCK/CONTINUE safe
      // point whose only pending word is a wake post (the wake-heavy
      // ring steady state). INV-RTS-002 unchanged: a real async leg
      // still takes the locked path at this same safe point.
      if (!f.deliveringAsync
          && !f.allocLimitEnabled
          && !f.skipAsyncPoll
          && !f.debugStepping
          && (f.pollFlags & POLL_ASYNC_BITS) == 0) {
        return -1;
      }
    }
    int delivered;
    synchronized (RtsLock.LOCK) {
      delivered = pollAsyncLocked(f, site);
    }
    f.refreshPollFlags();
    return delivered;
  }

  /*
   * Note [Poll Cold-Arm Extraction]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The allocation-limit breach arm of `pollAsyncLocked` built the limit
   * request inline (`HsException` plus `AsyncReq` allocation plus queue
   * enqueue); outlining keeps the locked scan loop small for C2. The
   * reset-then-enqueue order and the request fields are exactly the
   * replaced sequence, so the delivery the loop observes below is
   * unchanged.
   */

  /**
   * Cold allocation-limit breach leg of {@link #pollAsyncLocked} (See Note
   * [Poll Cold-Arm Extraction]): resets the counter to the owning
   * scheduler's immutable allocation-limit grace (the pinned
   * {@code rts/Schedule.c} {@code TSO_ALLOC_LIMIT} reset; a detached
   * fiber with no owning scheduler takes the embedded 300 KiB
   * default) and queues the {@code allocLimit} request, exactly like
   * the replaced inline arm. No launch property is re-read here: the
   * packaged lane validated its grace in the {@code JarMain}
   * preflight and passed it into the scheduler at construction.
   */
  private static void raiseAllocLimit(Fiber f) {
    Scheduler owner = f.scheduler;
    f.allocCounter.set(owner != null
        ? owner.allocLimitGrace
        : Scheduler.EMBEDDED_ALLOC_LIMIT_GRACE);
    f.enqueueAsync(
        new AsyncReq(
            0L,
            new HsException(HsException.USER, RtsExceptions.allocationLimitExceeded()),
            "allocLimit",
            null));
  }

  /** Keep the fallback path's check, dequeue, cancel, and request claim atomic. */
  private static int pollAsyncLocked(Fiber f, String site) {
    // W1.6 DO-2: raise gate at top of pollAsync — never CONTINUE-to-DONE over
    // a committed deliveringAsync (inbox drain / throwTo may set it mid-loop).
    if (f.deliveringAsync) {
      return Abi.RAISE;
    }
    // W12-4: materialize buffered charges before the raw limit read, so the
    // check observes every charge. No-op when nothing is buffered (notably
    // after Fiber.park already flushed on the BLOCK path).
    AllocationCounterOps.flushBuffered(f);
    if (f.allocLimitEnabled && f.allocCounter.get() < 0L) {
      // Cold breach leg is outlined (See Note [Poll Cold-Arm Extraction]).
      raiseAllocLimit(f);
    }
    if (f.skipAsyncPoll) {
      f.skipAsyncPoll = false;
      return -1;
    }
    if (f.asyncHarness != null) {
      return f.asyncHarness.tryDeliver(f, site);
    }
    // Consume the one-shot gate and delegate above exactly once. Only
    // already-revoked pending tombstones repeat this fallback loop.
    while (true) {
      // Deferred LOST delivery: preferential only while UNMASKED (TD-3).
      if (f.deferredAsync != null && f.mask == Abi.UNMASKED) {
        if (!AsyncHarness.maskAllows(f)) {
          return -1;
        }
        return raiseDeferred(f, site);
      }
      if (!AsyncHarness.deliverable(f)) {
        return -1;
      }
      AsyncReq req = f.pollAsync();
      if (req == null) {
        return -1;
      }
      // REVOKED requests are absent (DO-4); do not deliver.
      if (req.state() == AsyncReq.State.REVOKED) {
        continue;
      }
      CancelResult result = f.clearBlockForAsync();
      return applyCancelResult(f, req, result, site);
    }
  }

  /** Package-private for {@link AsyncHarness}; same three-way outcome. */
  static int applyCancelResult(Fiber f, AsyncReq req, CancelResult result, String site) {
    switch (result) {
      case REMOVED -> {
        // B3: the fault texts ride outlined (See Note
        // [B3 Hot-Cold Inline Splits] in MVar); identical faults.
        if (!req.claimRaised()) {
          return faultDoubleDeliveryCold(f, req);
        }
        if (f.raised != null && f.raised != req.exception) {
          return faultOverwriteRaiseCold(f, req);
        }
        f.deliveringAsync = true;
        f.raised = req.exception;
        // Slice 4: async delivery stamps the target's CCS (upstream
        // raiseAsync snapshots the target TSO), same gate as Fiber.raise.
        CostCentreStack.stampRaiseSite(f, req.exception);
        f.deferredLostToken = null;
        AsyncHarness.releaseSenderAtRaise(f, req);
        return Abi.RAISE;
      }
      case LOST -> {
        // Record lost wait token (freeze §3.3 / TD-4). Preferential deferred
        // marker only while UNMASKED (TD-3); masked LOST is ordinary LIFO.
        f.deferredLostToken = f.waitToken;
        if (f.mask == Abi.UNMASKED) {
          f.deferredAsync = req;
        } else {
          f.enqueueAsync(req);
        }
        return -1;
      }
      case NOT_INTERRUPTIBLE -> {
        // Leave the one-shot request pending (LIFO front); do not unwind.
        f.enqueueAsync(req);
        return -1;
      }
      default -> {
        return faultUnknownCancelCold(f, result, site);
      }
    }
  }

  /*
   * B3 cold diagnostic builders (See Note [B3 Hot-Cold Inline Splits] in
   * MVar): every string concatenation on the async delivery trajectory
   * ({@link #applyCancelResult}, {@link #raiseDeferred}) lives here, out
   * of the hot entries. Byte-identical fault classes and texts; delivery
   * order, claim winners, and mask predicates are untouched
   * (INV-RTS-002, INV-RTS-004 JMM ordering, INV-STACK-001..005). Zero new
   * flags, zero workload identity (INV-QUAL-006).
   */

  /** Cold tail of {@link #applyCancelResult}: the double-delivery fault text. */
  private static int faultDoubleDeliveryCold(Fiber f, AsyncReq req) {
    return f.fault("double delivery of " + req);
  }

  /** Cold tail of {@link #applyCancelResult}: the overwrite-raise fault text. */
  private static int faultOverwriteRaiseCold(Fiber f, AsyncReq req) {
    return f.fault("overwrite committed raise with " + req);
  }

  /** Cold tail of {@link #applyCancelResult}: the unknown-result fault text. */
  private static int faultUnknownCancelCold(Fiber f, CancelResult result, String site) {
    return f.fault("unknown CancelResult " + result + " at " + site);
  }

  /** Cold tail of {@link #raiseDeferred}: the double-delivery fault text. */
  private static int faultDoubleDeliverySiteCold(Fiber f, AsyncReq req, String site) {
    return f.fault("double delivery of deferred " + req + " at " + site);
  }

  /** Cold tail of {@link #raiseDeferred}: the overwrite-raise fault text. */
  private static int faultOverwriteRaiseSiteCold(Fiber f, AsyncReq req, String site) {
    return f.fault("overwrite committed raise with deferred " + req + " at " + site);
  }

  private static int raiseDeferred(Fiber f, String site) {
    AsyncReq req = f.deferredAsync;
    f.deferredAsync = null;
    if (req == null) {
      return -1;
    }
    if (req.state() == AsyncReq.State.REVOKED) {
      return -1;
    }
    // B3: the fault texts ride outlined (See Note
    // [B3 Hot-Cold Inline Splits] in MVar); identical faults.
    if (!req.claimRaised()) {
      return faultDoubleDeliverySiteCold(f, req, site);
    }
    if (f.raised != null && f.raised != req.exception) {
      return faultOverwriteRaiseSiteCold(f, req, site);
    }
    f.deliveringAsync = true;
    f.raised = req.exception;
    // Slice 4: async delivery stamps the target's CCS (upstream
    // raiseAsync snapshots the target TSO), same gate as Fiber.raise.
    CostCentreStack.stampRaiseSite(f, req.exception);
    f.deferredLostToken = null;
    AsyncHarness.releaseSenderAtRaise(f, req);
    return Abi.RAISE;
  }

  /**
   * Note [Top-Down Capability-Staged evalWhnf Window]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * W41-04 (`iso-w41-04`, PRD §4): bounded pre-staging of `evalWhnf` thunk
   * forces in `Capability` locals with bounce-before-side-effect `Fiber`
   * materialization (`-Dghcjvm.lazySpillWindow=true`, default `false` until
   * the A/B proves it; zero bytecode/runtime overhead when disabled: every
   * entry below reads the `static final` {@link #LAZY_SPILL_WINDOW} first
   * and the JIT folds the disabled path away).
   *
   * <p>Entry guards (ALL must hold; otherwise the legacy `Dispatcher` path
   * runs untouched): the kill switch is on,
   * {@link RtsSwitchPoints#isNoPrompts()} still holds (an active
   * `SP_NO_PROMPTS` invalidation fails closed; the compiler-side per-site
   * `isNoPrompts` cone metadata lives in `Codegen`/`JvmProductionLower`,
   * frozen by the Wave28B consolidation, so the runtime half
   * conservatively requires the global guard),
   * {@link DapRuntimeGate#isArmedFast()} is false (active JFR/DAP
   * invalidates),
   * {@link CausalJfrTelemetry#isEnabledFast()} is false,
   * {@code f.pollFlags == 0} (a pending async `throwTo`/inbox/limit/skip
   * delivery invalidates), {@code f.fuel > 0} (an exhausted quantum
   * bounces to the scheduler yield first), {@code f.state == RUNNING},
   * and {@link Fiber#canReserveFast} covers the full 16-frame worst case.
   * Every staging iteration re-checks the cheap legs (`pollFlags`,
   * `fuel`, `RUNNING`, prompts, DAP/JFR), so a `throwTo` planted
   * mid-window bounces at the next level instead of being lost.
   *
   * <p>Staging is top-down: level {@code depth} (`0`-based) records its
   * thunk in {@code cap.stageThunk[depth]} plus its return continuation in
   * {@code cap.stageInfo[depth]}; index `0` is the outermost force. This
   * matches the baseline `Dispatcher` push order exactly (nested enters
   * push `[F_outer .. F_inner <- top]`), so materialization iterates
   * `i = 0 .. depth-1` outer-to-inner. The superseded bottom-up
   * (unwind-time, inner-to-outer) design inverted the continuation stack
   * (PRD `C-05`), raced foreign wakeups past {@link Fiber#park} (`WE-1`),
   * stranded blackholes past {@link Fiber#raise} (`C-06`), and hid frames
   * from `cloneStack#` (`C-07`): all four close by materializing BEFORE
   * the safe point executes.
   *
   * <p>Bounce-before-side-effect: on ANY semantic safe point (`MVar`/`STM`
   * park, {@link Fiber#raise}, scheduler yield, async `throwTo` poll,
   * `cloneStack#`, or `depth == 16`) the window returns
   * {@link #BOUNCE_SENTINEL} and FIRST pushes the canonical
   * `(thunk, ThunkUpdate.frame())` pairs outer-to-inner via one
   * `reserve(0, 2*depth)` plus `pushR`/`pushInfo`, then clears
   * `stageThunk[0..depth-1]`/`stageInfo[0..depth-1]` to `null`
   * (INV-HEAP-002: zero root leaks), and only THEN runs the triggering
   * op on the canonical `Dispatcher` loop with a 100% materialized
   * `Fiber` stack. {@link Fiber#park} never executes while window frames
   * are unmaterialized, and no `Fiber` field is touched after `park`
   * returns (`WE-1`): post-park stage/bounce calls fail closed on
   * `state != RUNNING`.
   *
   * <p>Claim discipline: staging itself never claims (claim+enter is the
   * compiled `bN$thunkWhnf` worker's job per PRD §4 step 3, emitted by
   * the frozen compiler side). A worker that claimed must either publish
   * or revert per ADR 0013 L4; the bounce path keeps `ThunkUpdate`
   * frames above, so the synchronous unwind publishes the `RaiseClosure`
   * (or reverts) and never strands a `BLACKHOLE` (`C-06`).
   *
   * <p>INV-STACK-001/002/003: at every safe point all live Haskell state
   * is on `f.ws[]`/`f.rs[]`; Java locals and `Capability` staging hold
   * state only between safe points (bounded accelerator,
   * INV-STACK-004). Depth is counter-bounded (`16`), never
   * recursion-bounded, so deeper chains bounce through the standard path
   * instead of overflowing the Java stack (INV-STACK-005).
   */
  public static final Object BOUNCE_SENTINEL = new Object();

  /** W41-04 window capacity: fixed-size Java-locals tuple, register-friendly. */
  public static final int SPILL_WINDOW_MAX = Capability.SPILL_WINDOW_MAX;

  /**
   * W41-04 opt-in kill switch (`-Dghcjvm.lazySpillWindow=true`, default
   * `false` until the A/B proves it). Resolved once per process; every
   * entry below reads this `static final` first for zero disabled-path
   * overhead.
   */
  static final boolean LAZY_SPILL_WINDOW =
      Boolean.getBoolean("ghcjvm.lazySpillWindow");

  /** True when the W41-04 window was opted in at process start. */
  public static boolean spillWindowEnabled() {
    return LAZY_SPILL_WINDOW;
  }

  /**
   * W41-04 window entry guard: ALL PRD §4 legs must hold (see Note
   * [Top-Down Capability-Staged evalWhnf Window]). Fail-closed: any
   * refusal runs the legacy `Dispatcher` path with zero behavior change.
   */
  public static boolean spillWindowEligible(Fiber f) {
    if (!LAZY_SPILL_WINDOW) {
      return false;
    }
    if (f == null || f.state != FiberState.RUNNING) {
      return false;
    }
    if (f.pollFlags != 0 || f.fuel <= 0) {
      return false;
    }
    if (!RtsSwitchPoints.isNoPrompts()) {
      return false;
    }
    if (DapRuntimeGate.isArmedFast()) {
      return false;
    }
    if (CausalJfrTelemetry.isEnabledFast()) {
      return false;
    }
    return f.canReserveFast(0, 2 * SPILL_WINDOW_MAX);
  }

  /**
   * W41-04 top-down stage: record {@code thunk} (plus its return
   * continuation {@code cont}, which may be null at the RTS level) at
   * index {@code depth}. Returns false (fail closed, nothing recorded)
   * when the kill switch is off, {@code depth} is out of
   * {@code [0, 16)}, or any entry leg no longer holds (prompt/DAP/JFR
   * armed mid-window, async `pollFlags` raised, fuel spent, or the fiber
   * left `RUNNING`, notably across {@link Fiber#park}).
   */
  public static boolean spillTryStage(Fiber f, Capability cap, Thunk thunk, Info cont, int depth) {
    if (!LAZY_SPILL_WINDOW) {
      return false;
    }
    if (f == null || cap == null || thunk == null) {
      return false;
    }
    if (depth < 0 || depth >= SPILL_WINDOW_MAX) {
      return false;
    }
    // Never stage across a safe point: post-park (or otherwise
    // non-RUNNING) fibers fail closed instead of mutating (WE-1).
    if (f.state != FiberState.RUNNING) {
      return false;
    }
    if (f.pollFlags != 0 || f.fuel <= 0) {
      return false;
    }
    if (!RtsSwitchPoints.isNoPrompts()) {
      return false;
    }
    if (DapRuntimeGate.isArmedFast()) {
      return false;
    }
    if (CausalJfrTelemetry.isEnabledFast()) {
      return false;
    }
    cap.stageThunk[depth] = thunk;
    cap.stageInfo[depth] = cont;
    return true;
  }

  /**
   * W41-04 window clear: null `stageThunk[0..depth)` /
   * `stageInfo[0..depth)` (INV-HEAP-002: staged thunks never outlive the
   * window, so no dead updatee keeps garbage alive).
   */
  public static void spillClear(Capability cap, int depth) {
    if (cap == null) {
      return;
    }
    int n = Math.min(Math.max(depth, 0), SPILL_WINDOW_MAX);
    for (int i = 0; i < n; i++) {
      cap.stageThunk[i] = null;
      cap.stageInfo[i] = null;
    }
  }

  /**
   * W41-04 outer-to-inner materialization: push the canonical
   * `(thunk, ThunkUpdate.frame())` pairs for levels `0..depth-1` onto the
   * fiber (bit-for-bit the baseline nested-enter order), then clear the
   * staging slots. Returns false (with `f.raised` set by the failed
   * `reserve`, i.e. `STACK_OVERFLOW`) when the stack cannot grow; the
   * slots are still cleared so even the failure path retains nothing.
   */
  public static boolean spillMaterialize(Fiber f, Capability cap, int depth) {
    if (f == null || cap == null || depth <= 0) {
      spillClear(cap, depth);
      return true;
    }
    int n = Math.min(depth, SPILL_WINDOW_MAX);
    if (!f.reserve(0, 2 * n)) {
      spillClear(cap, depth);
      return false;
    }
    for (int i = 0; i < n; i++) {
      Thunk t = cap.stageThunk[i];
      if (t == null) {
        spillClear(cap, depth);
        f.fault("spill window hole at level " + i);
        return false;
      }
      f.pushR(t);
      f.pushInfo(ThunkUpdate.frame());
    }
    spillClear(cap, depth);
    return true;
  }

  /**
   * W41-04 fast-path commit: a WHNF value resolved with no safe point
   * hit. Clears the staging slots (zero frames pushed, zero retention)
   * and returns {@code result} in a CPU register.
   */
  public static Object spillCommit(Capability cap, int depth, Object result) {
    spillClear(cap, depth);
    return result;
  }

  /**
   * W41-04 bounce-before-side-effect: materialize outer-to-inner FIRST,
   * then hand the triggering op back to the canonical `Dispatcher` loop.
   * Returns {@link #BOUNCE_SENTINEL} when the `Fiber` stack is 100%
   * materialized; when `reserve` failed, returns the already-raised
   * `f.raised` (e.g. `STACK_OVERFLOW`) so the caller raises instead of
   * resuming. Either way the staging slots are clear on return.
   */
  public static Object spillBounce(Fiber f, Capability cap, int depth) {
    if (!spillMaterialize(f, cap, depth)) {
      return f != null && f.raised != null ? f.raised : BOUNCE_SENTINEL;
    }
    return BOUNCE_SENTINEL;
  }

  /**
   * W41-04 chunked chain driver (iterative, never recursive:
   * INV-STACK-005): stage `chain[0..count)` top-down, materializing each
   * full 16-frame window as it fills. Returns {@link #BOUNCE_SENTINEL}
   * (or the raised `STACK_OVERFLOW` on reserve failure) when any
   * materialization occurred, so the caller continues on the canonical
   * loop with a fully materialized stack; returns null when the whole
   * chain staged without a safe point (the window stays open and the
   * caller must {@link #spillCommit} or {@link #spillBounce} before the
   * next safe point).
   */
  public static Object spillDrainChain(Fiber f, Capability cap, Thunk[] chain, int count) {
    if (f == null || cap == null || chain == null || count <= 0) {
      return null;
    }
    boolean bounced = false;
    int depth = 0;
    for (int k = 0; k < count; k++) {
      if (depth >= SPILL_WINDOW_MAX || !spillTryStage(f, cap, chain[k], null, depth)) {
        Object bouncedStatus = spillBounce(f, cap, depth);
        bounced = true;
        depth = 0;
        if (bouncedStatus != BOUNCE_SENTINEL) {
          return bouncedStatus;
        }
        if (!spillTryStage(f, cap, chain[k], null, depth)) {
          return BOUNCE_SENTINEL;
        }
      }
      depth++;
    }
    if (bounced) {
      return spillBounce(f, cap, depth);
    }
    return null;
  }
}
