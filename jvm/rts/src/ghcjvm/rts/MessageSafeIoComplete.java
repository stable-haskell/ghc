// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Safe read/write completion for one parked fiber (Goal 0024 safe-io row).
 *
 * <p>{@code token} is the park cancel token ({@link WaitEdge} object identity,
 * WE-9) so the owner rejects ABA wakes. {@code result} is the worker-downcall
 * return (bytes transferred, 0 at EOF/empty, or -1); {@code errno} is the
 * captured downcall errno, meaningful on -1 only.
 *
 * <p>{@code failureText} separates the two completion kinds, exactly one of
 * which is ever set: null means a worker-downcall outcome ({@code result} /
 * {@code errno} authoritative, delivered into {@code w[0]} and — on -1 only —
 * the target's device cell); non-null means a worker-internal failure (downcall
 * threw, lease release failed, or the pool died), which the owner faults
 * loudly, ignoring {@code result} / {@code errno}.
 *
 * <p><b>Owner-apply contract (integrator implements in the Scheduler; this file
 * only documents it).</b> Mirror of the fdReady/fd completion discipline:
 * <ol>
 *   <li>DONE refuses; non-BLOCKED no-ops; a stale token is refused and counted
 *   (stale guard first, exactly like the fd FAILED arm).</li>
 *   <li>{@code failureText != null} faults the fiber with that text.</li>
 *   <li>Otherwise {@code result} lands in {@code w[0]}, and {@code errno} lands
 *   in the target's device cell if and only if {@code result == -1} (success
 *   preserves the cell, exactly like C).</li>
 *   <li>Release the wait state (clear {@code blockedOn} / {@code waitToken},
 *   awake the edge, READY, requeue) and unlink via {@code afterWake}.</li>
 * </ol>
 *
 * <p><b>Integrator wiring (not this slice).</b> Add this record to the {@code
 * Message} permits list and add the owner-apply case to the scheduler inbox
 * switch; map the park edge in the snapshot taker; wire the lane detach into
 * scheduler shutdown. This file compiles only once the permits entry exists.
 */
public record MessageSafeIoComplete(
    Fiber target, Object token, long result, int errno, String failureText) implements Message {
  public MessageSafeIoComplete {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (token == null) {
      throw new NullPointerException("token");
    }
  }
}
