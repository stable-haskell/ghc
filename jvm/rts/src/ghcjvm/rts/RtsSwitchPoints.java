// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.SwitchPoint;

/**
 * Whole-world speculative fast-path guards (Wave 13-0).
 *
 * <p>Five monotonic one-way guards. Each pairs a {@link SwitchPoint} with a
 * {@code () -> boolean} {@link MethodHandle} built by {@link
 * SwitchPoint#guardWithTest} ({@code true} fast target, {@code false} slow
 * fallback) and a {@code private static volatile boolean} flag. Hot callers
 * gate on {@code mh*().invokeExact()}: while valid, C2 / GraalVM 25 folds the
 * guard to zero instructions. The first operation that would falsify a guard
 * flips its flag inside a synchronized one-way helper and then calls {@link
 * SwitchPoint#invalidateAll}, which brings every JVM thread to a global
 * safepoint, so no thread can observe the fast path after the mutation it
 * guards against. Both {@code MethodHandle} callers ({@code invokeExact()})
 * and plain RTS callers ({@code is*()}) share the same unified state.
 *
 * <p>Guards (see {@code TODO.md} line 34):
 *
 * <ol>
 *   <li>{@code SP_SINGLE_CAPABILITY} — holds while only 1 RTS capability is
 *       active and no foreign OS-thread FFM callback has entered the runtime.
 *       Invalidated before starting capability {@code >= 2} ({@link
 *       Scheduler} constructor / {@code bindCarrier}) or entering a
 *       non-owner foreign callback ({@link BoundThread}).
 *   <li>{@code SP_NO_PIN_OR_SHRINK} — holds while no initially-unpinned
 *       mutable {@code ByteArray} has ever been pinned and no {@code
 *       ByteArray} has ever been shrunk. Wired ready for W13-1 ({@code
 *       ByteArray} calls {@link #invalidateNoPinOrShrink} there).
 *   <li>{@code SP_NO_COMPACT_REGIONS} — holds while no {@code Compact#}
 *       region has ever been allocated. Invalidated before creating the first
 *       {@code CompactRegion} ({@link CompactRegionOps}).
 *   <li>{@code SP_NO_PROMPTS} — holds while no delimited-continuation
 *       prompt / capture frame has ever been pushed. Invalidated before
 *       pushing the first prompt ({@link PromptTagOps}, {@link CaptureFrame})
 *       or capturing a continuation ({@link ContinuationCapture}).
 *   <li>{@code SP_NO_ASYNC_THROW} — holds while no {@code throwTo#} / {@code
 *       AsyncReq} has ever been queued against any fiber. Invalidated before
 *       enqueuing the first request ({@link KillThreadOps}, {@link Fiber},
 *       {@link Scheduler#throwTo}).
 * </ol>
 *
 * <p>Invalidation is idempotent: a fast-path {@code if (!flag) return;}
 * outside the lock means repeated {@code pin()} / {@code shrink()} / {@code
 * throwTo#} calls after the first pay no {@code invalidateAll} safepoint
 * cost. The guards never flip back except under {@link #resetForTests},
 * which reinstalls fresh {@code SwitchPoint}s plus {@code guardWithTest}
 * handles under lock for isolated unit tests (matching
 * {@code profiles/initial-profile.json} {@code registry_reset_in_tests}:
 * a registry reset between links in tests).
 *
 * <p>Deliberately absent from {@link Loader#RTS_ALLOWLIST}: generated
 * bytecode never names this class; only RTS helpers call it internally
 * (W13-2 owns {@code Loader.java}).
 */
public final class RtsSwitchPoints {
  private RtsSwitchPoints() {}

  /** Leaf lock for one-way transitions and test resets. Never held with RTS locks. */
  private static final Object LOCK = new Object();

  private static volatile boolean singleCapabilityActive = true;
  private static volatile boolean noPinOrShrink = true;
  private static volatile boolean noCompactRegions = true;
  private static volatile boolean noPrompts = true;
  private static volatile boolean noAsyncThrow = true;

  private static SwitchPoint spSingleCapability = new SwitchPoint();
  private static SwitchPoint spNoPinOrShrink = new SwitchPoint();
  private static SwitchPoint spNoCompactRegions = new SwitchPoint();
  private static SwitchPoint spNoPrompts = new SwitchPoint();
  private static SwitchPoint spNoAsyncThrow = new SwitchPoint();

  private static volatile MethodHandle mhSingleCapability = guardTrue(spSingleCapability);
  private static volatile MethodHandle mhNoPinOrShrink = guardTrue(spNoPinOrShrink);
  private static volatile MethodHandle mhNoCompactRegions = guardTrue(spNoCompactRegions);
  private static volatile MethodHandle mhNoPrompts = guardTrue(spNoPrompts);
  private static volatile MethodHandle mhNoAsyncThrow = guardTrue(spNoAsyncThrow);

  /**
   * A {@code () -> boolean} predicate folding to constant {@code true} while
   * {@code sp} is valid and to constant {@code false} after {@link
   * SwitchPoint#invalidateAll}.
   */
  private static MethodHandle guardTrue(SwitchPoint sp) {
    return sp.guardWithTest(
        MethodHandles.constant(boolean.class, true),
        MethodHandles.constant(boolean.class, false));
  }

  /** True while only 1 RTS capability is active and no foreign callback has entered. */
  public static boolean isSingleCapability() {
    return singleCapabilityActive;
  }

  /**
   * W13-4 single-carrier fast path: the one thread allowed to take the
   * zero-epoch Tier-0 lane in {@code ByteArray} scalar ops. Set only while a
   * Scheduler capability-0 run holds the single-capability speculation on
   * this thread (see {@code Scheduler.bindCarrier}); null everywhere else:
   * standalone multi-threaded unit tests, carriers {@code >= 1}, FFM
   * upcalls on foreign threads, and bound threads never register. A single
   * carrier cannot {@code pin()} or {@code shrink()} while itself
   * mid-{@code readInt8}/{@code writeInt8} (same-thread sequentiality), so
   * the epoch barriers are dead weight there; the epoch still guards every
   * other thread, including all standalone-test threads (registration null).
   *
   * <p>Contract: the registration is non-null only during Scheduler runs,
   * where {@code pin()}/{@code shrink()}/{@code resize()} are guest RTS ops
   * executing only on capability carriers. An off-carrier raw Java thread
   * mutating lifecycle state during a registered run is outside the guest
   * contract (no happens-before exists for it even under the epoch).
   */
  private static volatile Thread singleCarrierThread;

  /** The registered single-carrier thread, or null outside Scheduler runs. */
  static Thread singleCarrierThread() {
    return singleCarrierThread;
  }

  /** Claim the Tier-0 lane (capability 0 start under single speculation). */
  static void registerSingleCarrier(Thread t) {
    singleCarrierThread = t;
  }

  /** Release the Tier-0 lane when the carrier still holds it (idempotent). */
  static void clearSingleCarrier(Thread t) {
    if (singleCarrierThread == t) {
      singleCarrierThread = null;
    }
  }

  /**
   * W13-4 Tier-0 gate: true only on the registered single-carrier thread
   * while both the single-capability and the no-pin-or-shrink speculations
   * hold. The loser of any registration race fails the thread-identity
   * check and takes the epoch path, so the gate fails safe toward the
   * epoch everywhere except the one registered carrier.
   */
  static boolean isSingleCarrierFast() {
    return Thread.currentThread() == singleCarrierThread
        && isSingleCapability()
        && isNoPinOrShrink();
  }

  /** True while no {@code ByteArray} has ever been pinned-from-unpinned or shrunk. */
  public static boolean isNoPinOrShrink() {
    return noPinOrShrink;
  }

  /**
   * W20-1: combined single-capability zero-fence gate. True while only one RTS
   * capability is active and no array was ever pinned-from-unpinned or
   * shrunk. C2 folds the paired {@code SwitchPoint} guards
   * ({@link #mhSingleCapability} + {@link #mhNoPinOrShrink}) to a constant
   * {@code true} while both specs hold, so JIT-compiled scalar loops observe
   * zero fence traffic; the volatile boolean read here is the interpreted /
   * deopt path only.
   */
  public static boolean isSingleCapabilityAndNoPinOrShrink() {
    return singleCapabilityActive && noPinOrShrink;
  }

  /** True while no {@code Compact#} region has ever been allocated. */
  public static boolean isNoCompactRegions() {
    return noCompactRegions;
  }

  /** True while no prompt / capture frame has ever been pushed. */
  public static boolean isNoPrompts() {
    return noPrompts;
  }

  /** True while no {@code throwTo#} / {@code AsyncReq} has ever been queued. */
  public static boolean isNoAsyncThrow() {
    return noAsyncThrow;
  }

  /** Hot-loop predicate for the single-capability fast path. */
  public static MethodHandle mhSingleCapability() {
    return mhSingleCapability;
  }

  /** Hot-loop predicate for the no-pin-or-shrink fast path. */
  public static MethodHandle mhNoPinOrShrink() {
    return mhNoPinOrShrink;
  }

  /** Hot-loop predicate for the no-compact-regions fast path. */
  public static MethodHandle mhNoCompactRegions() {
    return mhNoCompactRegions;
  }

  /** Hot-loop predicate for the no-prompts fast path. */
  public static MethodHandle mhNoPrompts() {
    return mhNoPrompts;
  }

  /** Hot-loop predicate for the no-async-throw fast path. */
  public static MethodHandle mhNoAsyncThrow() {
    return mhNoAsyncThrow;
  }

  /** One-way: end single-capability speculation at a global safepoint. Idempotent. */
  public static void invalidateSingleCapability() {
    if (!singleCapabilityActive) {
      return;
    }
    synchronized (LOCK) {
      if (!singleCapabilityActive) {
        return;
      }
      singleCapabilityActive = false;
      // W13-4: drop the Tier-0 registration BEFORE the SwitchPoint flips,
      // so no thread can observe (single valid, stale carrier) afterwards.
      // Runs before starting capability >= 2 and before off-carrier FFM
      // upcall / bound-thread entry; the loser of any registration race
      // fails the thread-identity check and takes the epoch path.
      singleCarrierThread = null;
      SwitchPoint.invalidateAll(new SwitchPoint[] {spSingleCapability});
    }
  }

  /** One-way: end no-pin-or-shrink speculation at a global safepoint. Idempotent. */
  public static void invalidateNoPinOrShrink() {
    if (!noPinOrShrink) {
      return;
    }
    synchronized (LOCK) {
      if (!noPinOrShrink) {
        return;
      }
      noPinOrShrink = false;
      SwitchPoint.invalidateAll(new SwitchPoint[] {spNoPinOrShrink});
    }
  }

  /** One-way: end no-compact-regions speculation at a global safepoint. Idempotent. */
  public static void invalidateNoCompactRegions() {
    if (!noCompactRegions) {
      return;
    }
    synchronized (LOCK) {
      if (!noCompactRegions) {
        return;
      }
      noCompactRegions = false;
      SwitchPoint.invalidateAll(new SwitchPoint[] {spNoCompactRegions});
    }
  }

  /** One-way: end no-prompts speculation at a global safepoint. Idempotent. */
  public static void invalidateNoPrompts() {
    if (!noPrompts) {
      return;
    }
    synchronized (LOCK) {
      if (!noPrompts) {
        return;
      }
      noPrompts = false;
      SwitchPoint.invalidateAll(new SwitchPoint[] {spNoPrompts});
    }
  }

  /** One-way: end no-async-throw speculation at a global safepoint. Idempotent. */
  public static void invalidateNoAsyncThrow() {
    if (!noAsyncThrow) {
      return;
    }
    synchronized (LOCK) {
      if (!noAsyncThrow) {
        return;
      }
      noAsyncThrow = false;
      SwitchPoint.invalidateAll(new SwitchPoint[] {spNoAsyncThrow});
    }
  }

  /**
   * Reinstall fresh {@code SwitchPoint}s plus {@code guardWithTest} handles
   * and restore all flags, for isolated unit tests. Package-private: never
   * used by production code, which only observes monotonic invalidation.
   */
  static void resetForTests() {
    synchronized (LOCK) {
      // W13-4: standalone unit-test threads never register, so the Tier-0
      // lane starts closed on every reset (epoch quiescence by default).
      singleCarrierThread = null;
      singleCapabilityActive = true;
      noPinOrShrink = true;
      noCompactRegions = true;
      noPrompts = true;
      noAsyncThrow = true;
      spSingleCapability = new SwitchPoint();
      spNoPinOrShrink = new SwitchPoint();
      spNoCompactRegions = new SwitchPoint();
      spNoPrompts = new SwitchPoint();
      spNoAsyncThrow = new SwitchPoint();
      mhSingleCapability = guardTrue(spSingleCapability);
      mhNoPinOrShrink = guardTrue(spNoPinOrShrink);
      mhNoCompactRegions = guardTrue(spNoCompactRegions);
      mhNoPrompts = guardTrue(spNoPrompts);
      mhNoAsyncThrow = guardTrue(spNoAsyncThrow);
    }
  }
}
