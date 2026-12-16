// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;

/**
 * Owner-activity scope token (D-015 deferred migration ownership).
 *
 * <p>An activity records that a capability is actively dispatching, draining,
 * or applying on the owning thread, so a concurrent {@code migrate} request
 * defers instead of racing the owner step. Tokens nest on the same thread;
 * only the OUTERMOST close settles or aborts, and a nested close only
 * decrements depth (no sticky abort).
 *
 * <p>Token/registration discipline, all enforced under {@link RtsLock#LOCK}:
 * the token is allocated BEFORE the depth is registered, so an allocation
 * failure cannot leak a registration. Each token captures the owning thread
 * and its entry depth; {@code close} refuses a foreign thread, a repeated
 * close, an underflow, and an out-of-order (non-LIFO) close WITHOUT mutating
 * the live registration. Release of the registration and the successful
 * settlement (or the affected-queue abort) happen in ONE atomic lock section
 * at the safe handoff point — the outermost close — with the current owner
 * and activity re-read per head by the settlement itself. The lock is never
 * held across dispatch, message application, or native waits by this class.
 *
 * <p>Outcome rule: call {@link #markNormal} when the scoped work completes
 * without an escaping failure (including defined benign outcomes such as a
 * dispatch guard refusal); an unmarked outermost close aborts ONLY the
 * pending queues whose fiber CURRENTLY belongs to that capability and lets
 * the original {@link Throwable} propagate unchanged. An abort-time
 * bookkeeping failure is reported on a bounded best-effort diagnostic that
 * can never mask the original; a normal-path settlement failure propagates
 * loudly (this close may therefore throw on the normal path — callers in a
 * {@code finally} with a pending failure should be aware of that).
 */
final class OwnerActivity implements AutoCloseable {
  private Scheduler scheduler;
  private final Capability capability;
  private Thread ownerThread;
  private int entryDepth;
  private boolean normal;
  private boolean closed;

  private OwnerActivity(
      Scheduler scheduler, Capability capability, Thread ownerThread, int entryDepth) {
    this.scheduler = Objects.requireNonNull(scheduler, "scheduler");
    this.capability = Objects.requireNonNull(capability, "capability");
    this.ownerThread = Objects.requireNonNull(ownerThread, "ownerThread");
    this.entryDepth = entryDepth;
  }

  /**
   * Rearm a pooled token for reuse. Caller holds {@link RtsLock#LOCK} via
   * {@link #begin}; the token must be closed (fully unwound).
   */
  private void rearm(Scheduler scheduler, Thread ownerThread, int entryDepth) {
    this.scheduler = Objects.requireNonNull(scheduler, "scheduler");
    this.ownerThread = Objects.requireNonNull(ownerThread, "ownerThread");
    this.entryDepth = entryDepth;
    this.normal = false;
    this.closed = false;
  }

  /**
   * Open an activity on {@code capability} for the current thread. Nests when
   * this thread already owns one; another thread's live activity refuses.
   *
   * <p>Wave 29I: per-capability token pool. A closed pooled slot for the
   * entry depth is rearmed and reused (no allocation, no state retained);
   * a live pooled slot (a leaked token that was never closed) is never
   * clobbered — a fresh token is allocated so the leaked token keeps its
   * exact depth integrity for the out-of-order/double-close checks.
   */
  static OwnerActivity begin(Scheduler scheduler, Capability capability) {
    Objects.requireNonNull(scheduler, "scheduler");
    Objects.requireNonNull(capability, "capability");
    synchronized (RtsLock.LOCK) {
      Thread self = Thread.currentThread();
      Thread owner = capability.ownerActivityThread;
      if (owner != null && owner != self) {
        failForeignOwner(capability);
      }
      int entry = capability.ownerActivityDepth;
      if (entry >= 0 && entry < capability.activityPool.length) {
        OwnerActivity slot = capability.activityPool[entry];
        if (slot == null) {
          // Allocate the token BEFORE registering depth: allocation
          // failure cannot leak a registration.
          OwnerActivity token = new OwnerActivity(scheduler, capability, self, entry);
          capability.activityPool[entry] = token;
          return registerLocked(capability, self, entry);
        }
        if (slot.closed) {
          slot.rearm(scheduler, self, entry);
          return registerLocked(capability, self, entry);
        }
        // Live pooled slot: an unclosed leaked token. Allocate fresh so
        // the leaked token's state (!closed, entryDepth) is never
        // clobbered; the registration discipline below is unchanged.
        OwnerActivity token = new OwnerActivity(scheduler, capability, self, entry);
        return registerLocked(capability, token, self, entry);
      }
      // Allocate the token BEFORE registering depth: allocation failure
      // cannot leak a registration.
      OwnerActivity token = new OwnerActivity(scheduler, capability, self, entry);
      return registerLocked(capability, token, self, entry);
    }
  }

  /**
   * Shared registration tail for {@link #begin} (one outline instead of
   * four inline thread-plus-depth stores). The caller already holds {@link
   * RtsLock#LOCK} and allocated the token before registering, so an
   * allocation failure still cannot leak a registration.
   */
  private static OwnerActivity registerLocked(
      Capability capability, OwnerActivity token, Thread self, int entry) {
    capability.ownerActivityThread = self;
    capability.ownerActivityDepth = entry + 1;
    return token;
  }

  /**
   * Lock-held registration tail for a pooled slot that is already stored
   * at {@code entry} (reused or live-leaked): only the thread/depth
   * fields advance; the pool slot itself is untouched. Returns the slot.
   */
  private static OwnerActivity registerLocked(Capability capability, Thread self, int entry) {
    capability.ownerActivityThread = self;
    capability.ownerActivityDepth = entry + 1;
    return capability.activityPool[entry];
  }

  /** Cold foreign-owner refusal (byte-identical diagnostic). */
  private static void failForeignOwner(Capability capability) {
    throw new IllegalStateException(
        "owner activity owned by another thread cap=" + capability.id);
  }

  /**
   * Cold abort-time bookkeeping diagnostic (byte-identical rendering).
   * Bounded best-effort only: never masks the original abort failure.
   */
  private static void traceAbortFailure(
      Scheduler scheduler, Capability capability, Throwable abortFailure) {
    try {
      scheduler.trace.add(
          "owner-abort-failed cap=" + capability.id + " " + abortFailure);
    } catch (Throwable ignored) {
      // Bounded best-effort diagnostic only: never mask the original.
    }
  }

  /**
   * Mark normal completion of the scoped work (outermost outcome decides).
   * Same ownership discipline as {@link #close}: under {@link RtsLock#LOCK},
   * refuses a closed token and a foreign-thread caller without mutating the
   * live registration — a pooled token's stale holder must never flip a
   * rearmed activity's outcome, and no other thread may settle it normal.
   */
  void markNormal() {
    synchronized (RtsLock.LOCK) {
      if (closed) {
        throw new IllegalStateException("owner activity markNormal after close");
      }
      if (Thread.currentThread() != ownerThread) {
        throw new IllegalStateException("owner activity foreign-thread markNormal");
      }
      normal = true;
    }
  }

  /**
   * Close one nesting level. The outermost close releases the registration
   * and, in the SAME atomic lock section, settles (normal) or aborts
   * (abnormal, affected queues only). Refuses double close, foreign-thread
   * close, underflow, and out-of-order close without touching the live
   * registration.
   */
  @Override
  public void close() {
    synchronized (RtsLock.LOCK) {
      if (closed) {
        throw new IllegalStateException("owner activity double close");
      }
      if (Thread.currentThread() != ownerThread) {
        throw new IllegalStateException("owner activity foreign-thread close");
      }
      if (capability.ownerActivityDepth != entryDepth + 1) {
        throw new IllegalStateException("owner activity out-of-order close");
      }
      closed = true;
      int depth = entryDepth;
      capability.ownerActivityDepth = depth;
      if (depth != 0) {
        // Nested release: depth only. The outermost outcome alone settles.
        return;
      }
      capability.ownerActivityThread = null;
      if (normal) {
        // Wave 29I: the empty-migration case (99.999%) skips the
        // redundant settle step (and its lock acquisition) entirely;
        // settling an empty map is a no-op by contract.
        if (!scheduler.hasPendingMigrationsLocked()) {
          return;
        }
        // Normal-path settlement failure propagates loudly by contract.
        scheduler.settleOwnerActivity(capability);
        return;
      }
      try {
        scheduler.abortOwnerActivity(capability);
      } catch (Throwable abortFailure) {
        traceAbortFailure(scheduler, capability, abortFailure);
      }
    }
  }
}
