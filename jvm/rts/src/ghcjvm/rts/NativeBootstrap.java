// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Production native-profile bootstrap helper (Goal 0028): selects the four
 * Hello-critical native lanes in one fixed order.
 *
 * <p>Fixed selection order: {@link PosixFdOps}, {@link PosixTermOps},
 * {@link IconvOps}, {@link NativeMath}. The fd and termios lanes come first
 * because the Hello path is fd/terminal-critical: program stdio (read, write,
 * lseek, close, dup) and terminal attribute queries must bind before locale
 * decoding (iconv) and the libm math lanes, so a Hello run fails fast on the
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
 * action — the one-way, idempotent startup transition that binds the four
 * lanes. {@link #isNativeSelected()} is the observation — the AND of the four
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
 */
public final class NativeBootstrap {
  private NativeBootstrap() {}

  /**
   * One-way, idempotent native-profile selection across the four lanes in the
   * fixed order PosixFdOps, PosixTermOps, IconvOps, NativeMath. The first
   * failure throws {@code IllegalStateException} naming the failed selector
   * with the cause chained; earlier selections stay selected (one-way, NOT
   * all-or-nothing). Package-private: startup wiring and same-package checks
   * only.
   */
  static void selectNative() {
    try {
      PosixFdOps.selectNativeProfile();
    } catch (RuntimeException | Error e) {
      throw new IllegalStateException(
          "NativeBootstrap selectNative failed at PosixFdOps: " + e, e);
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
   * True once every lane reports its native profile (the AND of the four
   * {@code isNativeProfile()} flags). This is the preselected prerequisite
   * the integrator's safe-IO wiring guards on: it observes, never binds.
   * Package-private: startup wiring and same-package checks only.
   */
  static boolean isNativeSelected() {
    return PosixFdOps.isNativeProfile()
        && PosixTermOps.isNativeProfile()
        && IconvOps.isNativeProfile()
        && NativeMath.isNativeProfile();
  }
}
