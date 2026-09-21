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
 * <p>W0.7: {@link Fiber#park} is the sole {@link Abi#BLOCK} entry. After
 * {@code park} returns until this method returns {@link Abi#BLOCK}, the parking
 * carrier must not read or write Fiber fields (WE-1). Owner inbox drain
 * ({@link #drainOwnerInbox}) call sites are reserved for Goal 0023 at these
 * safe points, never under an object lock (WE-3 / WD-4).
 */
public final class Dispatcher {
  private Dispatcher() {}

  /**
   * Owner inbox drain placeholder (WE-3). W0.7 freezes the call-site rule:
   * semantic safe points only, not under a shared-object lock. No-op until
   * Goal 0023.
   */
  static void drainOwnerInbox(Fiber f) {
    if (f == null) {
      throw new NullPointerException("fiber");
    }
    // Goal 0023: apply queued Message values for f's owning capability.
  }

  /** Run until the fiber is done or faults. Returns DONE or FAULT. */
  public static int run(Fiber f) {
    int status = Abi.CONTINUE;
    while (true) {
      switch (status) {
        case Abi.CONTINUE -> {
          if (f.checking && f.next != null) {
            String violation = f.liveExtentViolation(f.next);
            if (violation != null) {
              return f.fault("live extent: " + violation);
            }
          }
          int delivered = pollAsync(f, "block");
          if (delivered >= 0) {
            status = delivered;
            continue;
          }
          Info i = f.next;
          status = i.code.run(i.label, f);
        }
        case Abi.RETURN -> {
          f.next = f.topInfo();
          status = Abi.CONTINUE;
        }
        case Abi.YIELD -> {
          // The scheduler of this version resumes the same fiber, unless the
          // fiber has asked to return the capability (Goal 0009).
          f.yields++;
          f.resetFuel();
          if (f.yieldToScheduler) {
            return Abi.YIELD;
          }
          if (f.checking && f.next != null) {
            String violation = f.liveExtentViolation(f.next);
            if (violation != null) {
              return f.fault("live extent: " + violation);
            }
          }
          int delivered = pollAsync(f, "yield");
          status = delivered >= 0 ? delivered : Abi.CONTINUE;
        }
        case Abi.ENTER -> {
          Object target = f.r[0];
          if (target instanceof Thunk thunk) {
            status = thunk.enter(f);
          } else if (target instanceof ApStack ap) {
            f.next = ap.entry();
            status = Abi.CONTINUE;
          } else if (target instanceof Pap || target instanceof Con) {
            // PAP and constructor values are already evaluated; return them.
            status = Abi.RETURN;
          } else {
            return f.fault("ENTER of non-closure: " + (target == null ? "null" : target.getClass().getName()));
          }
        }
        case Abi.BLOCK -> {
          // Fiber parked. After Fiber.park, this arm must not mutate wait-state
          // fields on the parking carrier (WE-1). pollAsync may deliver async.
          if (f.checking && f.waitToken != null && !hasResumeNext(f.next)) {
            return f.fault("BLOCK after park without ResumePoint in f.next (RC-2)");
          }
          int delivered = pollAsync(f, "block-wait");
          if (delivered >= 0) {
            status = delivered;
            continue;
          }
          // Scheduler resumes it; this run returns BLOCK without rewriting f.next.
          return Abi.BLOCK;
        }
        case Abi.DONE -> {
          return Abi.DONE;
        }
        case Abi.FAULT -> {
          return Abi.FAULT;
        }
        case Abi.RAISE -> {
          if (f.deliveringAsync) {
            status = AsyncUnwind.run(f);
            continue;
          }
          if (f.stackDepthRefs() == 0) {
            return f.uncaught();
          }
          status = f.topInfo().code.unwind(f);
        }
        default -> {
          return f.fault("status " + status + " is not implemented by this ABI version");
        }
      }
    }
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
    return ReEnter.isReEnter(next) || next.kind == Abi.RETURN_POINT;
  }

  /** Returns RAISE when delivered, else -1. Never uses Java interruption. */
  private static int pollAsync(Fiber f, String site) {
    if (f.skipAsyncPoll) {
      f.skipAsyncPoll = false;
      return -1;
    }
    if (f.asyncHarness != null) {
      return f.asyncHarness.tryDeliver(f, site);
    }
    if (!AsyncHarness.deliverable(f)) {
      return -1;
    }
    AsyncReq req = f.pollAsync();
    if (req == null) {
      return -1;
    }
    if (!req.markDelivered()) {
      return f.fault("double delivery of " + req);
    }
    f.deliveringAsync = true;
    f.raised = req.exception;
    f.clearBlockForAsync();
    return Abi.RAISE;
  }
}
