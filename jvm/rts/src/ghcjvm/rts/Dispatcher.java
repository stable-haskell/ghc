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
      return runInner(f, cap);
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
    if (id < 0 || id >= s.caps.size()) {
      throw new IllegalStateException("scheduled fiber capId " + id + " names no live capability");
    }
    Capability cap = s.caps.get(id);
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
   * The dispatch loop; {@link #run} binds the fiber around it.
   *
   * @param cap the capability scratch from {@link #mountForRun} (null for
   *     standalone fibers). The fiber is mounted on entry and stays mounted
   *     for every loop iteration: {@link Fiber#park} is the only in-loop
   *     unmount, and the BLOCK arm below remounts before continuing after a
   *     delivery. Every other arm (CONTINUE/YIELD/ENTER/RETURN/RAISE/DONE/
   *     FAULT/EXIT_REQUEST) never unmounts, so no other arm needs a remount.
   */
  private static int runInner(Fiber f, Capability cap) {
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
    int tick = 0;
    while (true) {
      switch (status) {
        case Abi.CONTINUE -> {
          // W12-4: re-enter buffering before any CONTINUE body (YIELD/RAISE
          // resumes re-arm here; idempotent while already active).
          AllocationCounterOps.enterNurseryBuffering(f);
          // O2-3: drain before READY→RUNNING so an applyWake cannot leave READY
          // across the rest of this dispatch iteration (park would throw).
          // W3-5b: a raised inboxPending drains on the next block boundary
          // instead of waiting for the 1024-tick throttle.
          if (!FAST_RUNTIME || ((tick++ & 1023) == 0) || inboxPending(f)) {
            drainAtSafePoint(f);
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
              if ((tick++ & 1023) == 0 || inboxPending(f)) {
                drainAtSafePoint(f);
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
              // W12-4: buffer charges while running Haskell code.
              AllocationCounterOps.enterNurseryBuffering(f);
              // Wave 22A (ISO-02a): re-arm the direct tail-call budget. Every
              // block entry starts a fresh excursion of at most TAIL_BUDGET
              // nested $direct tail frames (covers both the bounce path and
              // plain iteration).
              if (cap != null) {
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
                  // W12-4: buffer charges while running Haskell code.
                  AllocationCounterOps.enterNurseryBuffering(f);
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
          if (f.checking && f.next != null) {
            int bad = faultLiveExtentIfBad(f, f.next);
            if (bad != Integer.MIN_VALUE) {
              return bad;
            }
          }
          int delivered = pollAsync(f, "block");
          if (delivered >= 0) {
            status = delivered;
            continue;
          }
          Info i = f.next;
          if (i == null) {
            return faultNullNext(f);
          }
          // W12-4: buffer charges while running Haskell code.
          AllocationCounterOps.enterNurseryBuffering(f);
          // Wave 22A (ISO-02a): same re-arm as the fast loop above
          // (fallback block entry).
          if (cap != null) {
            cap.tailBudget = Capability.TAIL_BUDGET;
          }
          status = i.code.run(i.label, f);
          if (status == Abi.CONTINUE && f.fuel <= 0) {
            status = Abi.YIELD;
          }
        }
        case Abi.RETURN -> {
          f.next = unwindThunkUpdates(f);
          if (f.next == null) {
            AllocationCounterOps.exitNurseryBuffering(f);
            return Abi.FAULT;
          }
          status = f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
        }
        case Abi.YIELD -> {
          // The scheduler of this version resumes the same fiber, unless the
          // fiber has asked to return the capability (Goal 0009).
          f.yields++;
          f.resetFuel();
          if (f.yieldToScheduler) {
            AllocationCounterOps.exitNurseryBuffering(f);
            return Abi.YIELD;
          }
          drainAtSafePoint(f);
          if (f.checking && f.next != null) {
            int bad = faultLiveExtentIfBad(f, f.next);
            if (bad != Integer.MIN_VALUE) {
              return bad;
            }
          }
          int delivered = pollAsync(f, "yield");
          status = delivered >= 0 ? delivered : Abi.CONTINUE;
        }
        case Abi.ENTER -> {
          // D-168: every continuation-producing arm yields when the fuel is
          // spent, exactly like the fast loop above. f.next is always
          // installed first, so a YIELD resume re-enters from valid state.
          Object target = f.r[0];
          if (target instanceof Con || target instanceof Pap) {
            f.next = unwindThunkUpdates(f);
            if (f.next == null) {
              AllocationCounterOps.exitNurseryBuffering(f);
              return Abi.FAULT;
            }
            status = f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
          } else if (target instanceof Thunk thunk) {
            // W12-4: buffer charges while entering a thunk.
            AllocationCounterOps.enterNurseryBuffering(f);
            status = thunk.enter(f);
            if (status == Abi.CONTINUE) {
              status = f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
            } else if (status == Abi.RETURN) {
              f.next = unwindThunkUpdates(f);
              if (f.next == null) {
                AllocationCounterOps.exitNurseryBuffering(f);
                return Abi.FAULT;
              }
              status = f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
            }
          } else if (target instanceof ApStack ap) {
            f.next = ap.entry();
            status = f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
          } else {
            AllocationCounterOps.exitNurseryBuffering(f);
            return f.fault("ENTER of non-closure: " + (target == null ? "null" : target.getClass().getName()));
          }
        }
        case Abi.BLOCK -> {
          // Fiber parked. After Fiber.park, this arm must not mutate wait-state
          // fields on the parking carrier (WE-1). pollAsync may deliver async.
          drainAtSafePoint(f);
          if (f.checking && f.waitToken != null && !hasResumeNext(f.next)) {
            return f.fault("BLOCK after park without ResumePoint in f.next (RC-2)");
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
            status = delivered;
            continue;
          }
          // Scheduler resumes it; this run returns BLOCK without rewriting f.next.
          return Abi.BLOCK;
        }
        case Abi.DONE -> {
          // D-102: drain before publishing DONE: a throwTo posted after the
          // last throttled in-loop drain must raise instead of meeting an
          // already-DONE fiber. A committed delivery re-enters the loop.
          // D-129/EXIT_REQUEST: EXIT_REQUEST is noncatchable (Abi.java:31)
          // and must never be rewritten to RAISE — drain only on DONE with
          // no exit request, never on FAULT or EXIT_REQUEST.
          if (FAST_RUNTIME
              && (f.scheduler == null || f.scheduler.exitRequest == null)) {
            drainAtSafePoint(f);
            if (f.deliveringAsync) {
              status = Abi.RAISE;
              continue;
            }
          }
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
      if (f.stackDepthRefs() == 0) {
        return f.uncaught();
      }
      Info top = f.topInfo();
      // Wave 30C: inline the two-instruction MaskFrame restore (the most
      // common custom unwind on catch-heavy paths) instead of a ClassValue
      // lookup plus a virtual unwind call. Net stack/clearing effects are
      // exactly MaskFrame.unwind's.
      if (top == MaskFrame.frame()) {
        f.popR();
        f.mask = (int) f.popW();
        continue;
      }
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
      f.refreshPollFlags();
      DapRuntimeGate.onSafePointPoll(f);
      return;
    }
    int id = f.capId;
    if (id < 0 || id >= s.caps.size()) {
      // Wave 19 Track 4: keep the poll word synced on a dead capability.
      f.refreshPollFlags();
      DapRuntimeGate.onSafePointPoll(f);
      return;
    }
    s.caps.get(id).drainInbox();
    // Wave 19 Track 4: the drain may have cleared the inbox bit and applied
    // messages that queue async work; re-sync the summary word here so the
    // hot check observes the post-drain state without a second walk.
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

  private static int pollAsync(Fiber f, String site) {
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
    }
    int delivered;
    synchronized (RtsLock.LOCK) {
      delivered = pollAsyncLocked(f, site);
    }
    f.refreshPollFlags();
    return delivered;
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
      f.allocCounter.set(300L * 1024L);
      f.enqueueAsync(
          new AsyncReq(
              0L,
              new HsException(HsException.USER, RtsExceptions.allocationLimitExceeded()),
              "allocLimit",
              null));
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
        if (!req.claimRaised()) {
          return f.fault("double delivery of " + req);
        }
        if (f.raised != null && f.raised != req.exception) {
          return f.fault("overwrite committed raise with " + req);
        }
        f.deliveringAsync = true;
        f.raised = req.exception;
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
        return f.fault("unknown CancelResult " + result + " at " + site);
      }
    }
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
    if (!req.claimRaised()) {
      return f.fault("double delivery of deferred " + req + " at " + site);
    }
    if (f.raised != null && f.raised != req.exception) {
      return f.fault("overwrite committed raise with deferred " + req + " at " + site);
    }
    f.deliveringAsync = true;
    f.raised = req.exception;
    f.deferredLostToken = null;
    AsyncHarness.releaseSenderAtRaise(f, req);
    return Abi.RAISE;
  }
}
