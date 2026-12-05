// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.atomic.LongAdder;

/**
 * Post-G/H phase attribution RTS counters (Astra plan item 1).
 *
 * <p>Default-off diagnostic counters for the {@code throwTo} delivery paths
 * (direct, Slice-G masked slot, queued slow-path, dead target), fiber
 * park/wake transitions, Slice-G carrier-pool hits vs fresh allocations,
 * synchronous {@code catch#} handler transfers vs flat-handler {@link Pap}
 * fallback materializations, STM root-transaction starts and flat/general
 * commits vs conflict/retry/abort outcomes, thunk black-hole claims, and
 * update-frame pushes.
 *
 * <p>Gating: a single explicit runtime property, {@code
 * ghcjvm.rts.counters}. Only the exact value {@code "true"}
 * (case-insensitive) enables counting; anything else — unset, {@code
 * "false"}, or any invalid spelling — leaves counting disabled
 * (fail-closed). The verdict is folded once into the {@code static final}
 * {@link #ENABLED} flag, so every bump site compiles to a single
 * JIT-folded branch: when disabled, each bump inlines to nothing (zero
 * hot-path branch/allocation overhead, verified by the phase-counters
 * triad); when enabled, each bump is one {@link LongAdder} increment.
 * No benchmark, symbol, or workload identity appears anywhere on these
 * paths (INV-QUAL-006): every hook is structural (delivery outcome,
 * frame identity, transaction outcome).
 *
 * <p>Reporting: {@link #reportJson()} renders every counter in fixed
 * declaration order as one deterministic single-line JSON object (no
 * timestamps, no addresses, no iteration order). {@link #printNow()}
 * emits the {@code rts.counters <json>} line on standard output, but only
 * when enabled (silent otherwise). {@link StartupTimings} appends the same
 * object as a separate {@code rts_counters} record to its trace file on
 * shutdown when both the trace and these counters are enabled; the
 * existing phase-record schema is untouched (no new keys on phase
 * records, no behavior change when disabled).
 *
 * <p>See Note [TVar Commit-to-Wake Lock Order and Watcher Census] in
 * {@link TVar} for the fail-closed discipline this gate shares with the
 * TVar watcher census (garbage fails closed to disabled; no zero-cost
 * hot-path branch when disabled).
 *
 * <p>See Note [B3 Alloc-Counters Inline Budget] in {@link AllocationCharge}:
 * every bump keeps only its folded gate and one {@link LongAdder} increment
 * (14 bytes of bytecode each); rendering and reset stay on the cold
 * print/shutdown/test paths.
 */
public final class RtsCounters {
  private RtsCounters() {}

  /** Single explicit opt-in: {@code -Dghcjvm.rts.counters=true}. */
  public static final String PROPERTY = "ghcjvm.rts.counters";

  /**
   * True exactly when {@code ghcjvm.rts.counters} is set to {@code "true"}
   * (case-insensitive). Folded once at class load; every other spelling —
   * including garbage — fails closed to {@code false}.
   */
  public static final boolean ENABLED = isExplicitlyTrue(System.getProperty(PROPERTY));

  private static boolean isExplicitlyTrue(String value) {
    return "true".equalsIgnoreCase(value);
  }

  // Declaration order is the report order (reportJson reads them in this
  // order, so the line is deterministic).
  private static final LongAdder throwToDirect = new LongAdder();
  private static final LongAdder throwToMaskedSlot = new LongAdder();
  private static final LongAdder throwToSlowBlocked = new LongAdder();
  private static final LongAdder throwToSlowDelivered = new LongAdder();
  private static final LongAdder throwToDead = new LongAdder();
  private static final LongAdder fiberPark = new LongAdder();
  private static final LongAdder fiberWake = new LongAdder();
  private static final LongAdder carrierPoolHit = new LongAdder();
  private static final LongAdder carrierPoolMiss = new LongAdder();
  private static final LongAdder syncHandlerTransfer = new LongAdder();
  private static final LongAdder syncPapFallback = new LongAdder();
  private static final LongAdder stmRootStarted = new LongAdder();
  private static final LongAdder stmFlatCommit = new LongAdder();
  private static final LongAdder stmGeneralCommit = new LongAdder();
  private static final LongAdder stmConflictRetry = new LongAdder();
  private static final LongAdder stmRetryPark = new LongAdder();
  private static final LongAdder stmAbort = new LongAdder();
  private static final LongAdder stmDirectCommit = new LongAdder();
  private static final LongAdder blackholeClaim = new LongAdder();
  private static final LongAdder updateFramePush = new LongAdder();

  /** Fused single-lock owner-immediate {@code throwTo} delivery. */
  public static void bumpThrowToDirect() {
    if (!ENABLED) {
      return;
    }
    throwToDirect.increment();
  }

  /** Slice-G masked-target single-slot {@code throwTo} park. */
  public static void bumpThrowToMaskedSlot() {
    if (!ENABLED) {
      return;
    }
    throwToMaskedSlot.increment();
  }

  /** Slow-path {@code throwTo} that queued/parked the sender. */
  public static void bumpThrowToSlowBlocked() {
    if (!ENABLED) {
      return;
    }
    throwToSlowBlocked.increment();
  }

  /** Slow-path {@code throwTo} that delivered synchronously (escalated). */
  public static void bumpThrowToSlowDelivered() {
    if (!ENABLED) {
      return;
    }
    throwToSlowDelivered.increment();
  }

  /** {@code throwTo} at an already-dead target. */
  public static void bumpThrowToDead() {
    if (!ENABLED) {
      return;
    }
    throwToDead.increment();
  }

  /** {@link Fiber#park} entry (all blockers funnel through it). */
  public static void bumpPark() {
    if (!ENABLED) {
      return;
    }
    fiberPark.increment();
  }

  /** Owner-side successful unpark of a {@code BLOCKED} fiber. */
  public static void bumpWake() {
    if (!ENABLED) {
      return;
    }
    fiberWake.increment();
  }

  /** Slice-G carrier-pool checkout reused a scrubbed DONE shell. */
  public static void bumpCarrierPoolHit() {
    if (!ENABLED) {
      return;
    }
    carrierPoolHit.increment();
  }

  /** {@code forkIO} allocated a fresh fiber instead of reusing a shell. */
  public static void bumpCarrierPoolMiss() {
    if (!ENABLED) {
      return;
    }
    carrierPoolMiss.increment();
  }

  /** Synchronous {@code catch#} raise committed to the handler inline. */
  public static void bumpSyncHandlerTransfer() {
    if (!ENABLED) {
      return;
    }
    syncHandlerTransfer.increment();
  }

  /** Cold path materialized a flat-handler {@link Pap} (lazy geometries). */
  public static void bumpSyncPapFallback() {
    if (!ENABLED) {
      return;
    }
    syncPapFallback.increment();
  }

  /** A parentless root STM transaction started. */
  public static void bumpStmRootStarted() {
    if (!ENABLED) {
      return;
    }
    stmRootStarted.increment();
  }

  /** Root transaction committed with an inline-only (flat) log. */
  public static void bumpStmFlatCommit() {
    if (!ENABLED) {
      return;
    }
    stmFlatCommit.increment();
  }

  /** Root transaction committed via the overflow/general path. */
  public static void bumpStmGeneralCommit() {
    if (!ENABLED) {
      return;
    }
    stmGeneralCommit.increment();
  }

  /** Root transaction must re-run (conflict or condemned re-entry). */
  public static void bumpStmConflictRetry() {
    if (!ENABLED) {
      return;
    }
    stmConflictRetry.increment();
  }

  /** Root transaction parked on its read-set watches (retry). */
  public static void bumpStmRetryPark() {
    if (!ENABLED) {
      return;
    }
    stmRetryPark.increment();
  }

  /** Root transaction aborted (stale read or empty-read retry). */
  public static void bumpStmAbort() {
    if (!ENABLED) {
      return;
    }
    stmAbort.increment();
  }

  /** {@link AtomicallyFrame} dispatcher-bypass inline commit. */
  public static void bumpStmDirectCommit() {
    if (!ENABLED) {
      return;
    }
    stmDirectCommit.increment();
  }

  /** A thunk won its black-hole claim (single evaluation owner). */
  public static void bumpBlackholeClaim() {
    if (!ENABLED) {
      return;
    }
    blackholeClaim.increment();
  }

  /**
   * A {@link ThunkUpdate} frame was pushed. Called from the single {@link
   * Fiber#pushInfoCold} special-frame funnel so every producer (enter path,
   * direct forcers, selectors, generated code) is attributed. Folds to
   * nothing when disabled.
   */
  public static void bumpUpdateFramePush() {
    if (!ENABLED) {
      return;
    }
    updateFramePush.increment();
  }

  /**
   * Deterministic single-line JSON object with every counter in
   * declaration order. Zero allocation discipline applies only to the
   * hot path; rendering allocates (explicit print/shutdown only).
   */
  public static String reportJson() {
    // Cold path (print/shutdown/test only): one pre-sized builder instead
    // of a 20-link concat chain, so no intermediate strings are retained.
    // Field order and spelling are unchanged (declaration order).
    StringBuilder sb = new StringBuilder(512);
    sb.append("{\"throwToDirect\":").append(throwToDirect.sum())
        .append(",\"throwToMaskedSlot\":").append(throwToMaskedSlot.sum())
        .append(",\"throwToSlowBlocked\":").append(throwToSlowBlocked.sum())
        .append(",\"throwToSlowDelivered\":").append(throwToSlowDelivered.sum())
        .append(",\"throwToDead\":").append(throwToDead.sum())
        .append(",\"fiberPark\":").append(fiberPark.sum())
        .append(",\"fiberWake\":").append(fiberWake.sum())
        .append(",\"carrierPoolHit\":").append(carrierPoolHit.sum())
        .append(",\"carrierPoolMiss\":").append(carrierPoolMiss.sum())
        .append(",\"syncHandlerTransfer\":").append(syncHandlerTransfer.sum())
        .append(",\"syncPapFallback\":").append(syncPapFallback.sum())
        .append(",\"stmRootStarted\":").append(stmRootStarted.sum())
        .append(",\"stmFlatCommit\":").append(stmFlatCommit.sum())
        .append(",\"stmGeneralCommit\":").append(stmGeneralCommit.sum())
        .append(",\"stmConflictRetry\":").append(stmConflictRetry.sum())
        .append(",\"stmRetryPark\":").append(stmRetryPark.sum())
        .append(",\"stmAbort\":").append(stmAbort.sum())
        .append(",\"stmDirectCommit\":").append(stmDirectCommit.sum())
        .append(",\"blackholeClaim\":").append(blackholeClaim.sum())
        .append(",\"updateFramePush\":").append(updateFramePush.sum())
        .append('}');
    return sb.toString();
  }

  /**
   * Emit the deterministic {@code rts.counters <json>} report line on
   * standard output. Silent unless counters are enabled.
   */
  public static void printNow() {
    if (!ENABLED) {
      return;
    }
    System.out.println("rts.counters " + reportJson());
  }

  /** Test-only: zero every counter (no-op unless enabled). */
  static void resetForTest() {
    if (!ENABLED) {
      return;
    }
    throwToDirect.reset();
    throwToMaskedSlot.reset();
    throwToSlowBlocked.reset();
    throwToSlowDelivered.reset();
    throwToDead.reset();
    fiberPark.reset();
    fiberWake.reset();
    carrierPoolHit.reset();
    carrierPoolMiss.reset();
    syncHandlerTransfer.reset();
    syncPapFallback.reset();
    stmRootStarted.reset();
    stmFlatCommit.reset();
    stmGeneralCommit.reset();
    stmConflictRetry.reset();
    stmRetryPark.reset();
    stmAbort.reset();
    stmDirectCommit.reset();
    blackholeClaim.reset();
    updateFramePush.reset();
  }
}
