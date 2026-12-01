// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Production native-profile bootstrap helper (Goal 0028): selects the five
 * Hello-critical native lanes in one fixed order.
 *
 * <p>Fixed selection order: {@link PosixFdOps}, {@link LibcStdioOps},
 * {@link PosixTermOps}, {@link IconvOps}, {@link NativeMath}. The fd lane
 * comes first because the Hello path is fd-critical, and the libc stdio
 * lane binds immediately after it (it resolves both symbols from that
 * exact bound library path and refuses without it); termios follows
 * because terminal attribute queries must bind before locale decoding
 * (iconv) and the libm math lanes, so a Hello run fails fast on the
 * lanes it cannot live without rather than on an auxiliary lane.
 *
 * <p>Failure semantics: the first failing selector aborts the sequence by
 * throwing {@code IllegalStateException} naming the failed selector with the
 * underlying failure as the cause. Earlier selections stay selected: every
 * underlying selector is one-way and idempotent, so a partial selection is
 * sticky and a later retry only binds the lanes that are still pure.
 * Selection is therefore explicitly NOT all-or-nothing; callers that need a
 * fully native profile must observe {@link #isNativeSelected()} afterwards.
 *
 * <p>Select versus preselected, precisely: {@link #selectNative()} is the
 * action — the one-way, idempotent startup transition that binds the five
 * lanes. {@link #isNativeSelected()} is the observation — the AND of the five
 * underlying {@code isNativeProfile()} flags, reporting whether every lane is
 * already bound. The integrator's safe-IO wiring treats the preselected state
 * as its prerequisite: native IO lanes may run only when
 * {@code isNativeSelected()} is true; selecting is startup's job, observing
 * is the call site's guard. The two never collapse: re-calling the action is
 * a no-op once bound, and reading the observation never binds anything.
 *
 * <p>The pure profile stays the default. Nothing here auto-selects: no static
 * initializer, no lazy binding on first use, no CLI parsing, no wiring into
 * {@link Main#runIo}. The integrator owns the {@code --profile} flag and the
 * {@code runIo} call site; this helper is the single ordered selection these
 * wire into.
 *
 * <p>Caller contract: startup wiring only, called before capability execution
 * begins. This helper has no thread or capability interaction of its own: no
 * locks beyond the selectors' own, no scheduler contact, no fiber state. Each
 * underlying selector is already thread-safe and idempotent, so concurrent
 * startup calls are benign, but the supported shape is one call on the
 * startup path.
 *
 * <p>Visibility confinement follows {@link NativeMath}: selection and the
 * profile flag are package-private (startup selection and same-package checks
 * only), because the guest-code loader validates class names, not members,
 * and a public selector would be reachable from guest bytecode and would
 * defeat pure-profile refusal.
 *
 * <p>Signal selection is an EXPLICIT second pair ({@link #selectSignalNative},
 * {@link #isSignalSelected}), not a sixth/seventh lane of {@link #selectNative}:
 * {@link PosixSignalOps} selection needs {@code -Dghcjvm.posi.lib=<absolute
 * libposixsignal path>} (the just-built C library), a prerequisite the five
 * libc/libm lanes do not share; folding it in would break the five-lane
 * fail-fast contract. Startup calls both pairs; selection eagerly
 * validates every library and symbol (fail-closed) while the expensive
 * {@code downcallHandle} adapters link lazily on first use (Wave 33H).
 * The drain ({@link SignalIngressDrain}) is selected here but runs only
 * on the pinned owner thread/capability at safe points — selection never
 * starts polling.
 */
public final class NativeBootstrap {
  private NativeBootstrap() {}

  /**
   * One-way, idempotent native-profile selection across the five lanes in the
   * fixed order PosixFdOps, LibcStdioOps, PosixTermOps, IconvOps,
   * NativeMath. The stdio lane selects immediately after PosixFdOps, whose
   * bound library it resolves from. The first failure throws {@code
   * IllegalStateException} naming the failed selector with the cause
   * chained; earlier selections stay selected (one-way, NOT
   * all-or-nothing). Package-private: startup wiring and same-package checks
   * only.
   *
   * <p>Pinned single-call contract (see {@code NativeBootstrapCheck}): one
   * call selects all five lanes. Phased startup calls {@link
   * #selectNativeCritical} early and {@link #selectNativeAuxiliary} after
   * link instead; direct callers keep this single-call shape.
   */
  static void selectNative() {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at PosixFdOps: " + e, e);
    }
    try {
      LibcStdioOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at LibcStdioOps: " + e, e);
    }
    try {
      PosixTermOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at PosixTermOps: " + e, e);
    }
    try {
      IconvOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at IconvOps: " + e, e);
    }
    try {
      NativeMath.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at NativeMath: " + e, e);
    }
  }

  /**
   * SLICE F phased selection, Hello-critical half: the fd + libc-stdio
   * lanes only, in the pinned order (stdio still resolves from the bound
   * fd library). Startup calls this first, before the jar scan and link,
   * so the earliest path binds only what every program needs. One-way and
   * idempotent like {@link #selectNative}; the first failure throws {@code
   * IllegalStateException} naming the failed selector. Package-private:
   * startup wiring and same-package checks only.
   */
  static void selectNativeCritical() {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at PosixFdOps: " + e, e);
    }
    try {
      LibcStdioOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at LibcStdioOps: " + e, e);
    }
  }

  /**
   * SLICE F phased selection, deferred half: termios, iconv, and libm, in
   * the pinned order, after the jar scan and link and before the run (see
   * the {@code SLICE F deferred lanes} sites in {@link Main} and {@link
   * JarMain}). Startup calls {@link #selectNativeCritical} first; this
   * completes the same five-lane end state {@link #selectNative}
   * establishes, so {@link #isNativeSelected} and all fail-closed gates
   * observe exactly the historical values before any Haskell executes.
   * One-way and idempotent; the first failure throws {@code
   * IllegalStateException} naming the failed selector. Package-private:
   * startup wiring and same-package checks only.
   */
  static void selectNativeAuxiliary() {
    try {
      PosixTermOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at PosixTermOps: " + e, e);
    }
    try {
      IconvOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at IconvOps: " + e, e);
    }
    try {
      NativeMath.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at NativeMath: " + e, e);
    }
  }

  /**
   * True once every lane reports its native profile (the AND of the five
   * {@code isNativeProfile()} flags). This is the preselected prerequisite
   * the integrator's safe-IO wiring guards on: it observes, never binds.
   * Package-private: startup wiring and same-package checks only.
   */
  static boolean isNativeSelected() {
    return PosixFdOps.isNativeProfile()
        && LibcStdioOps.isNativeProfile()
        && PosixTermOps.isNativeProfile()
        && IconvOps.isNativeProfile()
        && NativeMath.isNativeProfile();
  }

  /**
   * One-way, idempotent signal-profile selection in the fixed order
   * PosixSignalOps, SignalIngressDrain, SignalTerminal. The first failure
   * throws {@code IllegalStateException} naming the failed selector with
   * the cause chained; earlier selections stay selected (one-way, NOT
   * all-or-nothing). Requires {@code -Dghcjvm.posi.lib} for the
   * disposition lane; without it the PosixSignalOps selector refuses
   * loudly. The terminal lane binds getpid/kill from the proven
   * PosixTermOps provider, so this must run after {@link #selectNative}
   * (direct callers) or after {@link #selectNativeAuxiliary} (phased
   * startup, which completes the same five-lane end state) — never
   * before the term lane binds.
   * Package-private: startup wiring and same-package checks only.
   */
  static void selectSignalNative() {
    try {
      PosixSignalOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectSignalNative failed at PosixSignalOps: " + e, e);
    }
    try {
      SignalIngressDrain.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectSignalNative failed at SignalIngressDrain: " + e, e);
    }
    try {
      SignalTerminal.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectSignalNative failed at SignalTerminal: " + e, e);
    }
  }

  /**
   * True once all three signal lanes report their native profile. This is
   * the observation the production runMainIO path guards install on: it
   * observes, never binds. Package-private: startup wiring and
   * same-package checks only.
   */
  static boolean isSignalSelected() {
    return PosixSignalOps.isNativeProfile()
        && SignalIngressDrain.isNativeProfile()
        && SignalTerminal.isNativeProfile();
  }
}
