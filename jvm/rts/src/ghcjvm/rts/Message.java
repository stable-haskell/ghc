// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Cross-fiber effect delivered through {@link Waker#postToOwner} (W0.7 / WE-3).
 *
 * <p>Owner drains at semantic safe points only (dispatcher between blocks), not
 * inside a block and not while holding an object lock (WD-4). Append order under
 * the shared RTS lock is Goal 0023 / R2-5; this freeze does not claim
 * single-threaded evidence of FIFO. On migrate, forward when {@link Fiber#capId}
 * mismatches; do not apply locally.
 *
 * <p>Reachability (REACHABILITY-AND-GC §4): every message holds a strong
 * {@link Fiber} reference that is a <em>scheduler administrative root</em>
 * owned by the capability inbox. It is neither {@link WaitEdge.EdgeClass#ADMIN_ONLY}
 * nor {@link WaitEdge.EdgeClass#RESOURCE_TO_WAITER}. Classification lands in the
 * Goal 0012 edge table; W0.7 freezes the obligation so an inbox cannot appear
 * unclassified.
 *
 * <p>Note [B3 RTS Message Wakeup Hot-Path Budget]: every message record keeps
 * its hot constructor and accessors within HotSpot C2 {@code FreqInlineSize}
 * (325 B, measured from the real compiled {@code .class} bytes by
 * {@code PerfRtsMessageWakeB3Check}) with zero {@code invokedynamic} string
 * concatenation and zero {@code new} allocations on the success path, so a
 * post allocates exactly the one record object. All refusal construction
 * ({@code rejectNull*} builders) and all diagnostic rendering ({@code
 * describe} builders behind the records' {@code toString}) live out of line
 * in explicitly cold private statics; {@code toString} output stays
 * byte-identical to the generated record rendering. Components, order,
 * nullability, and token-identity ABA checks are unchanged, so {@code
 * throwTo} delivery semantics (INV-RTS-002) and VarHandle/JMM publication
 * ordering (INV-RTS-004) are untouched. 100% general-purpose: no workload,
 * symbol, or constant special-casing, zero new flags.
 */
public sealed interface Message
    permits MessageWakeup,
        MessageThrowTo,
        MessageHandOffComplete,
        MessageBlackHoleWake,
        MessageBlockedIndefinitely,
        MessageFdComplete,
        MessageFdReadyComplete,
        MessageSafeIoComplete,
        MessageShutdown {
  /** Fiber the owner must apply this message to. */
  Fiber target();
}
