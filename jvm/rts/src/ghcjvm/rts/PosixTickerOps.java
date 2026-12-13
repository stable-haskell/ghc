// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Real {@code rtsTimerSignal} / {@code stopTimer} legs for pinned
 * unix-2.8.8.0 {@code System.Posix.Signals} /
 * {@code System.Posix.Process.Internals} (slot timer63):
 * {@code rtsTimerSignal} is the pinned CInt constant read by
 * {@code reservedSignals = addSignal rtsTimerSignal emptySignalSet}
 * (guest sigset bit only; no host signal is delivered), and
 * {@code stopTimer} is the {@code capi unsafe} {@code IO ()} call
 * {@code pPrPr_disableITimers} makes immediately before
 * {@code execvpe} in {@code executeFile}.
 *
 * <p>See Note [Unix Ticker Signal StopTimer] below. No FFM downcall
 * is made by either leg: both are pure JVM-RTS operations whose
 * C counterparts touch no libc symbol (the ticker and the itimer
 * they governed do not exist in this RTS).
 */
public final class PosixTickerOps {
  private PosixTickerOps() {}

  // ---- rtsTimerSignal / stopTimer (pinned rts/Timer.c ABI) ----
  //
  // Note [Unix Ticker Signal StopTimer]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // Pinned GHC {@code rts/Timer.c}: {@code stopTimer} adds 1 to the
  // SEQ_CST {@code timer_disabled} counter and calls
  // {@code stopTicker()} only on the 0->1 transition when
  // {@code tickInterval != 0}; {@code startTimer} (RTS/C-internal
  // only, paired around {@code fork()} in process-1.6.29.0
  // {@code cbits/posix/fork_exec.c}, never a guest import) subtracts
  // 1 and restarts only on the return to 0. Pinned unix-2.8.8.0
  // {@code System/Posix/Process/Internals.hsc} declares
  // {@code foreign import capi unsafe "Rts.h stopTimer"
  // pPrPr_disableITimers :: IO ()} with the comment "disables the
  // itimer, which would otherwise cause confusing signals to be
  // sent to the new process", called immediately before the
  // {@code execvpe}/{@code execvp}/{@code execv}/{@code execve}
  // family in {@code executeFile} (all three Process variants share
  // the one mangled label in ff48.tsv).
  //
  // JVM scheduler semantics: this RTS has NO signal-based ticker.
  // {@link TimerService} REAL mode is driven by scheduler-ingress
  // {@code fireDue()} with explicitly no driver thread, and no
  // SIGALRM handler is installed anywhere in the RTS. Spawn goes
  // through {@code ProcessBuilder} ({@link PosixSpawnOps}), never an
  // in-process fork/exec, so no host itimer can leak into a child
  // image and no ticker signal can interrupt a fork. The faithful
  // leg is therefore the counter itself: a saturating increment
  // mirroring {@code timer_disabled} (saturation so the count can
  // never wrap to "running"), whose 0->1 transition performs NO
  // host action. In particular {@code stopTimer} must not disable,
  // pause or otherwise touch {@link TimerService}: guest interval
  // timers are scheduler state, not a host signal ticker, and the
  // pinned purpose (no itimer signal in the exec'd image) is
  // already vacuous here. C {@code stopTimer} touches no errno, so
  // this leg preserves the {@link DeviceErrno} cell exactly.
  //
  // {@code rtsTimerSignal}: pinned GHC {@code rts/include/rts/
  // Timer.h} declares {@code int rtsTimerSignal (void)}. Every
  // pinned ticker returns a fixed macro: Pthread.c, TimerFd.c and
  // Setitimer.c return {@code SIGALRM}; only TimerCreate.c returns
  // {@code SIGVTALRM}. Ticker selection in the pinned build picks
  // TimerFd on Linux and Pthread on Darwin, both SIGALRM. SIGALRM
  // is numerically 14 on both supported LP64 profiles (Darwin
  // {@code sys/signal.h} {@code SIGALRM 14}; Linux asm-generic
  // {@code signal.h} {@code SIGALRM 14} for aarch64 and x86_64) —
  // pinned per profile in {@link Layout} below, never assumed for
  // an unlisted host, and range-checked against
  // {@link SignalHandlerStore#nsig()} (Darwin 32, Linux 65) before
  // it is returned, so the guest sigset bit always names a signo
  // this RTS tables. The C function cannot fail and writes no
  // errno, so this leg preserves the cell too. Returning 0 or -1
  // instead would make the guest {@code sigaddset} fail EINVAL and
  // poison the {@code reservedSignals} CAF; SIGVTALRM would be
  // platform-divergent (26/29) and wrong for the pinned profile.

  /** One pinned host profile's ticker-signal constant. */
  static final class Layout {
    final String name;
    final int sigalrm;

    Layout(String name, int sigalrm) {
      this.name = name;
      this.sigalrm = sigalrm;
    }
  }

  private static final Layout DARWIN64 = new Layout("darwin64", 14);
  private static final Layout LINUX64 = new Layout("linux64", 14);

  /** The pinned layout for this JVM; refuses loudly elsewhere. */
  static Layout layout() {
    return layoutFor(
        System.getProperty("os.name", ""), System.getProperty("os.arch", ""));
  }

  /**
   * The pinned layout for an explicit {@code os.name}/{@code os.arch}
   * probe (hermetic seam for checks; OS detection mirrors
   * {@link PosixTimesOps#layoutFor}). LP64 Darwin/Linux only.
   */
  static Layout layoutFor(String os, String arch) {
    if (os == null || arch == null) {
      throw new IllegalStateException(
          "REFUSED: PosixTickerOps has no pinned ticker layout for null os/arch");
    }
    String lower = os.toLowerCase(java.util.Locale.ROOT);
    boolean lp64 = arch.equals("aarch64") || arch.equals("arm64")
        || arch.equals("x86_64") || arch.equals("amd64");
    if ((lower.contains("mac") || lower.contains("darwin")) && lp64) {
      return DARWIN64;
    }
    if (lower.contains("linux") && lp64) {
      return LINUX64;
    }
    throw new IllegalStateException(
        "REFUSED: PosixTickerOps has no pinned ticker layout for os.name="
            + os + " os.arch=" + arch);
  }

  /**
   * {@code rtsTimerSignal}: the pinned ticker signal (SIGALRM, 14)
   * for this profile, range-checked against the RTS signal table
   * bound. No downcall, no errno publish: the cell is preserved.
   */
  public static int rtsTimerSignal() {
    return rtsTimerSignalForLayout(layout());
  }

  /** Range-checked constant read for an explicit layout (check seam). */
  static int rtsTimerSignalForLayout(Layout layout) {
    int sig = layout.sigalrm;
    int bound = SignalHandlerStore.nsig();
    if (sig < 1 || sig >= bound) {
      throw new IllegalStateException(
          "REFUSED: PosixTickerOps rtsTimerSignal " + sig + " (" + layout.name
              + ") outside the RTS signal table 1.." + (bound - 1));
    }
    return sig;
  }

  /** Mirrors {@code timer_disabled} in pinned {@code rts/Timer.c}. */
  private static final java.util.concurrent.atomic.AtomicLong TIMER_DISABLED =
      new java.util.concurrent.atomic.AtomicLong(0L);

  /** Saturating increment: {@code Long.MAX_VALUE} stays put, never wraps. */
  static long incrementSaturating(long count) {
    return count >= Long.MAX_VALUE ? Long.MAX_VALUE : count + 1L;
  }

  /**
   * {@code stopTimer}: saturating {@code timer_disabled} increment.
   * The upstream 0->1 {@code stopTicker()} transition has no host
   * action here (no signal ticker exists; {@link TimerService} is
   * scheduler-ingress driven and is deliberately untouched). The
   * errno cell is preserved, exactly as in C.
   */
  public static void stopTimer() {
    TIMER_DISABLED.updateAndGet(PosixTickerOps::incrementSaturating);
  }

  /** Current {@code timer_disabled} count (check seam). */
  static long timerDisabledCountForTest() {
    return TIMER_DISABLED.get();
  }
}
