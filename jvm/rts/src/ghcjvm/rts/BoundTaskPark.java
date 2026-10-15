// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Typed park-classifier inputs for the bound-task slice (Goal 0028; adopted
 * seam in Goal 0024).
 *
 * <p>{@link #classify} builds the exact typed decision the integrator's
 * SafeIo snapshot arm consumes (placed before the unpaired-ingress-token
 * refusal in {@code RootSnapshot}): lane, fiber, direction, token, plus the
 * lane's active-or-return-pending evidence. A fully paired live wait keeps
 * the parked continuation {@link Decision#ALWAYS_LIVE}; every unpaired,
 * foreign, direction-mismatched, or request-less wait refuses loudly. There
 * is deliberately no bound-root shortcut: a bound fiber classifies by the
 * same evidence as any other fiber. No global interruptibility predicate is
 * introduced or consulted; per-lane {@link Blocker#interruptibility}
 * declarations (SAFE lanes stay non-interruptible) are unchanged.
 *
 * <p>Storage pins are the shared {@link NativeOpLease} registry, consumed
 * directly: fd lanes use {@link NativeOpLease#acquire}, the SAFE strerror
 * lane uses the span-only {@link NativeOpLease#acquireSpan} (no fd lane, no
 * second registry), the close hook consults {@link
 * NativeOpLease#leasedCount}, and the worker releases in its {@code finally}
 * after native return. There is deliberately no bound-task-private span
 * registry: slot leases ARE {@link NativeOpLease} objects (see {@link
 * BoundTask.NativeRequest#lease}), so one pin count governs close for every
 * lane.
 */
public final class BoundTaskPark {
  private BoundTaskPark() {}

  /** Typed wait direction for the classifier (never a boolean or string). */
  public enum Direction {
    /** fd read wait: pairs {@link WaitEdge.Kind#FD_READ}. */
    READ,
    /** fd write wait: pairs {@link WaitEdge.Kind#FD_WRITE}. */
    WRITE,
    /** SAFE strerror wait: pairs {@link WaitEdge.Kind#SAFE_STRERROR}. */
    STRERROR
  }

  /** Classifier decision. The integrator maps refusals to snapshot failure. */
  public enum Decision {
    /** Fully paired live wait: the continuation stays a semantic root. */
    ALWAYS_LIVE,
    /** blockedOn/waitToken disagree (null, foreign, or kind/direction mismatch). */
    REFUSE_UNPAIRED,
    /** No active or return-pending request backs this wait. */
    REFUSE_NO_REQUEST,
    /** The token is not this fiber's {@link WaitEdge}. */
    REFUSE_FOREIGN_TOKEN
  }

  /**
   * Typed classifier input: the lane that owns the wait, the parked fiber,
   * the wait direction, the fiber's park token, and the lane's
   * active-or-return-pending evidence for exactly this (fiber, token) wait.
   */
  public record ParkInput(
      Blocker lane, Fiber fiber, Direction direction, Object token, boolean activeOrReturnPending) {
    /** Compact guard: lane, fiber, and direction are always required. */
    public ParkInput {
      if (lane == null) {
        throw new NullPointerException("BoundTaskPark.ParkInput lane");
      }
      if (fiber == null) {
        throw new NullPointerException("BoundTaskPark.ParkInput fiber");
      }
      if (direction == null) {
        throw new NullPointerException("BoundTaskPark.ParkInput direction");
      }
    }
  }

  /**
   * Classify one parked wait. Returns {@link Decision#ALWAYS_LIVE} exactly
   * when the token is this fiber's {@link WaitEdge} on this lane with the
   * kind the direction requires and the lane reports the wait active or
   * return-pending. Pure: no locks, no mutation.
   */
  public static Decision classify(ParkInput in) {
    if (in == null) {
      throw new NullPointerException("BoundTaskPark.classify input");
    }
    Object token = in.token();
    if (!(token instanceof WaitEdge edge)) {
      return token == null ? Decision.REFUSE_UNPAIRED : Decision.REFUSE_FOREIGN_TOKEN;
    }
    if (edge.waiter != in.fiber()) {
      return Decision.REFUSE_FOREIGN_TOKEN;
    }
    if (edge.resource != in.lane()) {
      return Decision.REFUSE_UNPAIRED;
    }
    WaitEdge.Kind want =
        switch (in.direction()) {
          case READ -> WaitEdge.Kind.FD_READ;
          case WRITE -> WaitEdge.Kind.FD_WRITE;
          case STRERROR -> WaitEdge.Kind.SAFE_STRERROR;
        };
    if (edge.kind != want) {
      return Decision.REFUSE_UNPAIRED;
    }
    if (!in.activeOrReturnPending()) {
      return Decision.REFUSE_NO_REQUEST;
    }
    return Decision.ALWAYS_LIVE;
  }
}
