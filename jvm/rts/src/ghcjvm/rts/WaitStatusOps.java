// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * The seven {@code <sys/wait.h>} status macros the pinned
 * {@code unix-2.8.8.0:System.Posix.Process.Internals} capi wrappers
 * bind as {@code CInt -> CInt} (slot waitstat53, Goal 0037):
 * {@code WIFEXITED}, {@code WEXITSTATUS}, {@code WIFSIGNALED},
 * {@code WTERMSIG}, {@code WIFSTOPPED}, {@code WSTOPSIG} and
 * {@code WCOREDUMP}. Each is a pure {@code int -> int} bit test or
 * extraction on the 32-bit {@code CInt} status word; no memory is
 * read, errno is never touched, and there is no native transition.
 * Predicate macros return the C comparison value {@code 1}/{@code 0};
 * {@code WCOREDUMP} returns the raw core-flag mask ({@code 128} or
 * {@code 0}), exactly as the C macro does.
 *
 * <p>Pinned semantics, read from the local headers:
 *
 * <ul>
 *   <li>Darwin (Apple SDK {@code sys/wait.h}): {@code _WSTATUS(x) =
 *       _W_INT(x) & 0177} and {@code _WSTOPPED = 0177};
 *       {@code WIFEXITED(x)} is {@code _WSTATUS(x) == 0};
 *       {@code WIFSIGNALED(x)} is {@code _WSTATUS(x) != _WSTOPPED &&
 *       _WSTATUS(x) != 0}; {@code WIFSTOPPED(x)} is
 *       {@code _WSTATUS(x) == _WSTOPPED && WSTOPSIG(x) != 0x13}
 *       (the continued case, {@code WIFCONTINUED(x)}: stop signal
 *       {@code 0x13} == SIGCONT, is excluded);
 *       {@code WEXITSTATUS(x)} is {@code (_W_INT(x) >> 8) & 0xff}
 *       under {@code __DARWIN_UNIX03} (the modern default);
 *       {@code WSTOPSIG(x)} is the <em>unmasked</em> arithmetic
 *       {@code _W_INT(x) >> 8}; {@code WTERMSIG(x)} is
 *       {@code _WSTATUS(x)}; {@code WCOREDUMP(x)} is
 *       {@code _W_INT(x) & WCOREFLAG} with {@code WCOREFLAG=0200}
 *       ({@code 0x80}).</li>
 *   <li>Linux (glibc {@code bits/waitstatus.h}, glibc-2.42-47-dev):
 *       {@code __WEXITSTATUS} and {@code __WSTOPSIG} are both
 *       {@code ((status) & 0xff00) >> 8} (masked);
 *       {@code __WTERMSIG} is {@code (status) & 0x7f};
 *       {@code __WIFEXITED} is {@code __WTERMSIG == 0};
 *       {@code __WIFSIGNALED} is
 *       {@code ((signed char)(((status) & 0x7f) + 1) >> 1) > 0};
 *       {@code __WIFSTOPPED} is {@code ((status) & 0xff) == 0x7f}
 *       (no SIGCONT exclusion; the continued status is the distinct
 *       whole-word {@code __W_CONTINUED == 0xffff}, whose low byte
 *       {@code 0xff} already fails the {@code 0x7f} test);
 *       {@code __WCOREDUMP} is {@code (status) & 0x80}
 *       ({@code __WCOREFLAG}).</li>
 * </ul>
 *
 * <p>Where the profiles agree (exit/signal core tests, masked exit
 * status, terminating signal, core mask) the formulas coincide; they
 * differ in {@code WIFSTOPPED} (Darwin excludes the SIGCONT stop,
 * Linux tests the whole low byte) and in {@code WSTOPSIG} (Darwin
 * unmasked shift, Linux masked byte). Both differences are observable
 * on adversarial status words (continued encodings
 * {@code 0x137f}/{@code 0xffff}, high bits above bit 15, negative
 * words) and are pinned by {@code WaitStatusOps53Check}.
 *
 * <p>Profile selection follows {@code os.name} per call (Darwin/mac
 * spellings select Darwin, Linux selects Linux, mirroring
 * {@link PosixPidOps#enosysFor}); any other platform refuses loudly.
 * Only the seven facade methods are public, for the emitter's
 * {@code invokestatic} call sites; the per-profile cores stay
 * package-private for the same-package check.
 */
public final class WaitStatusOps {
  private WaitStatusOps() {}

  /** {@code WIFEXITED}: 1 when the child exited normally. */
  public static int wifExited(int status) {
    return wifExitedOn(darwin(), status);
  }

  /** {@code WEXITSTATUS}: the masked exit code, bits 8..15. */
  public static int wExitStatus(int status) {
    return wExitStatusOn(darwin(), status);
  }

  /** {@code WIFSIGNALED}: 1 when the child was killed by a signal. */
  public static int wifSignaled(int status) {
    return wifSignaledOn(darwin(), status);
  }

  /** {@code WTERMSIG}: the terminating signal, bits 0..6. */
  public static int wTermSig(int status) {
    return wTermSigOn(darwin(), status);
  }

  /** {@code WIFSTOPPED}: 1 when the child is stopped (not continued). */
  public static int wifStopped(int status) {
    return wifStoppedOn(darwin(), status);
  }

  /** {@code WSTOPSIG}: the stopping signal (Darwin unmasked, Linux masked). */
  public static int wStopSig(int status) {
    return wStopSigOn(darwin(), status);
  }

  /** {@code WCOREDUMP}: the raw core-flag mask, {@code 128} or {@code 0}. */
  public static int wCoreDump(int status) {
    return wCoreDumpOn(darwin(), status);
  }

  // ---- Per-profile cores (package seam for the hermetic check) ----

  static int wifExitedOn(boolean darwin, int status) {
    // Darwin _WSTATUS == 0; Linux __WTERMSIG == 0. Same mask.
    return (status & 0x7f) == 0 ? 1 : 0;
  }

  static int wExitStatusOn(boolean darwin, int status) {
    // Darwin __DARWIN_UNIX03: (x >> 8) & 0xff; Linux: (x & 0xff00) >> 8.
    return (status & 0xff00) >> 8;
  }

  static int wifSignaledOn(boolean darwin, int status) {
    if (darwin) {
      // _WSTATUS != _WSTOPPED && _WSTATUS != 0.
      int termsig = status & 0x7f;
      return termsig != 0x7f && termsig != 0 ? 1 : 0;
    }
    // glibc: ((signed char)(((status) & 0x7f) + 1) >> 1) > 0.
    return ((byte) ((status & 0x7f) + 1) >> 1) > 0 ? 1 : 0;
  }

  static int wTermSigOn(boolean darwin, int status) {
    // Darwin _WSTATUS; Linux __WTERMSIG. Same mask.
    return status & 0x7f;
  }

  static int wifStoppedOn(boolean darwin, int status) {
    if (darwin) {
      // _WSTATUS == _WSTOPPED && WSTOPSIG != 0x13 (SIGCONT): stopped
      // and not continued.
      return (status & 0x7f) == 0x7f && !wifContinuedOn(true, status) ? 1 : 0;
    }
    // ((status) & 0xff) == 0x7f; the continued word 0xffff fails here.
    return (status & 0xff) == 0x7f ? 1 : 0;
  }

  static int wStopSigOn(boolean darwin, int status) {
    // Darwin: unmasked arithmetic _W_INT(x) >> 8. Linux: masked byte.
    return darwin ? status >> 8 : (status & 0xff00) >> 8;
  }

  static int wCoreDumpOn(boolean darwin, int status) {
    // Darwin WCOREFLAG (0200); Linux __WCOREFLAG (0x80). Same mask.
    return status & 0x80;
  }

  /**
   * {@code WIFCONTINUED} (not a pinned capi wrapper; the exclusion that
   * shapes each profile's {@code WIFSTOPPED}): Darwin is
   * {@code _WSTATUS == _WSTOPPED && WSTOPSIG == 0x13}; Linux is the
   * whole-word {@code status == 0xffff}.
   */
  private static boolean wifContinuedOn(boolean darwin, int status) {
    if (darwin) {
      return (status & 0x7f) == 0x7f && wStopSigOn(true, status) == 0x13;
    }
    return status == 0xffff;
  }

  // ---- Profile selection ----

  private static boolean darwin() {
    return darwinFor(System.getProperty("os.name", ""));
  }

  /**
   * Whether an {@code os.name} probe string selects the Darwin
   * profile: {@code mac}/{@code darwin} spellings select Darwin,
   * {@code linux} selects Linux, anything else refuses loudly. A
   * {@code null} probe refuses with {@link IllegalArgumentException},
   * mirroring {@link PosixPidOps#enosysFor}.
   */
  static boolean darwinFor(String osName) {
    if (osName == null) {
      throw new IllegalArgumentException("osName must be non-null");
    }
    String lower = osName.toLowerCase(java.util.Locale.ROOT);
    if (lower.contains("mac") || lower.contains("darwin")) {
      return true;
    }
    if (lower.contains("linux")) {
      return false;
    }
    throw new IllegalStateException(
        "REFUSED: WaitStatusOps has no pinned wait-status semantics for os.name=" + osName);
  }
}
