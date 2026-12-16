// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Managed logical signal-handler table (Goal 0028 signal facility).
 *
 * <p>FACT (pinned native, {@code rts/posix/Signals.c} @ {@code 2c2ebfa8},
 * stable-ghc-9.14): the RTS keeps one global {@code signal_handlers} array
 * indexed by signo, grown on demand by {@code more_handlers} with new slots
 * filled {@code STG_SIG_DFL}; {@code stg_sig_install} returns the previous
 * slot value and stores the newly installed SPI only after a successful
 * {@code sigaction}. The SPI vocabulary is {@code rts/include/rts/Signals.h}:
 * {@code STG_SIG_DFL=-1}, {@code STG_SIG_IGN=-2}, {@code STG_SIG_ERR=-3},
 * {@code STG_SIG_HAN=-4}, {@code STG_SIG_RST=-5}.
 *
 * <p>This class is that table, managed: a program-wide array indexed by
 * signo, {@code STG_SIG_DFL}-filled, with no raw GHC objects (plain ints
 * only, so no semantic-root participation is claimed and none is needed).
 * The OS-disposition half ({@code sigaction}, the self-pipe) is owned by
 * {@link PosixSignalOps}; this class never performs a native call.
 *
 * <p>Scope is PROGRAM/RUNTIME-wide, following {@link RuntimeGlobalStore} and
 * {@link SavedTermiosStore}: records persist verbatim across the terminal
 * {@link PosixSignalOps} detach (which uninstalls nothing) and are never
 * cleared on Scheduler shutdown. There is deliberately no reset: native
 * frees the table only at process exit ({@code freeSignalHandlers}), and
 * checks run in fresh JVMs. The Scheduler-owner ingress, the
 * runHandlers-table bridge, and the Admission/Codegen row are
 * integrator-staged and are not referenced here.
 *
 * <p>Ordering (INV-RTS-004): every method is {@code synchronized} on this
 * class, the analog of native {@code sig_mutex}. Lock order with the
 * disposition half is fixed: {@code PosixSignalOps} private lock first, then
 * this class (via {@link #record}/{@link #priorSpi}); this class never takes
 * another lock, so the order cannot invert. No {@code VarHandle}, no CAS.
 *
 * <p>Validation is fail-closed: a signo outside {@code 1..nsig()-1} or an
 * SPI outside the five pinned values refuses loudly ({@code
 * IllegalStateException} with a {@code REFUSED} prefix). The table bound is
 * {@code 32} on Darwin (FACT, observed: {@code __DARWIN_NSIG} in the host
 * SDK {@code sys/signal.h}) and {@code 65} on Linux (RECORDED glibc
 * {@code _NSIG}, unverified on this host); any other OS refuses. The bound
 * is the single source shared with {@link PosixSignalOps} install
 * validation; the two {@code os.name} gates fail closed identically.
 */
public final class SignalHandlerStore {
  private SignalHandlerStore() {}

  /** Logical "default disposition" SPI (pinned {@code rts/Signals.h}). */
  public static final int STG_SIG_DFL = -1;

  /** Logical "ignore" SPI (pinned {@code rts/Signals.h}). */
  public static final int STG_SIG_IGN = -2;

  /** Installation-error supplier (pinned {@code rts/Signals.h}). */
  public static final int STG_SIG_ERR = -3;

  /** Logical "Haskell handler" SPI (pinned {@code rts/Signals.h}). */
  public static final int STG_SIG_HAN = -4;

  /** Logical "one-shot resetting handler" SPI (pinned {@code rts/Signals.h}). */
  public static final int STG_SIG_RST = -5;

  /** Logical table indexed by signo; {@code STG_SIG_DFL}-filled; lazy under the class lock. */
  private static int[] table;

  /**
   * Table bound: valid signi are {@code 1..nsig()-1}. Package-private: the
   * single bound shared with {@link PosixSignalOps} and the in-package
   * checks. Darwin {@code 32} is SDK-observed; Linux {@code 65} is recorded
   * from glibc and unverified on this host; anything else refuses.
   */
  static int nsig() {
    String os = System.getProperty("os.name", "");
    if (os.startsWith("Mac")) {
      return 32;
    }
    if (os.equals("Linux")) {
      return 65;
    }
    throw refuseUnknownOs(os);
  }

  /** Cold unknown-OS refusal (See Note [B3 Signals Conc Inline Budget] in {@link SignalIngressDrain}). */
  private static IllegalStateException refuseUnknownOs(String os) {
    return new IllegalStateException(
        "REFUSED: SignalHandlerStore unknown os.name '" + os + "': no signal table bound pinned");
  }

  /** The live table, allocating and {@code STG_SIG_DFL}-filling on first use. Callers hold the lock. */
  private static int[] table() {
    if (table == null) {
      int bound = nsig();
      table = new int[bound];
      for (int i = 0; i < bound; i++) {
        table[i] = STG_SIG_DFL;
      }
    }
    return table;
  }

  private static void checkSig(int sig, String what) {
    // B3 (See Note [B3 Signals Conc Inline Budget] in
    // {@link SignalIngressDrain}): the retained single bound load feeds the
    // cold refusal builder as an argument, so the hot entries carry zero
    // string concatenation.
    int bound = nsig();
    if (sig < 1 || sig >= bound) {
      throw refuseSig(what, sig, bound);
    }
  }

  private static void checkSpi(int spi, String what) {
    if (spi != STG_SIG_DFL
        && spi != STG_SIG_IGN
        && spi != STG_SIG_ERR
        && spi != STG_SIG_HAN
        && spi != STG_SIG_RST) {
      throw refuseSpi(what, spi);
    }
  }

  /** Cold signo-range refusal (See Note [B3 Signals Conc Inline Budget] in {@link SignalIngressDrain}). */
  private static IllegalStateException refuseSig(String what, int sig, int bound) {
    return new IllegalStateException(
        "REFUSED: SignalHandlerStore " + what + " signo " + sig + " outside 1.." + (bound - 1));
  }

  /** Cold bad-SPI refusal (See Note [B3 Signals Conc Inline Budget] in {@link SignalIngressDrain}). */
  private static IllegalStateException refuseSpi(String what, int spi) {
    return new IllegalStateException(
        "REFUSED: SignalHandlerStore " + what + " bad spi " + spi + " (want one of -1..-5)");
  }

  /**
   * Record {@code spi} for {@code sig}, returning the prior logical SPI.
   * Mirrors the native table update ({@code signal_handlers[sig] = spi} with
   * the previous value returned). Out-of-range signi and non-SPI values
   * refuse loudly and leave the table unchanged.
   *
   * @return the prior logical SPI for {@code sig} ({@code STG_SIG_DFL} when never recorded)
   */
  public static synchronized int record(int sig, int spi) {
    checkSig(sig, "record");
    checkSpi(spi, "record");
    int[] live = table();
    int prior = live[sig];
    live[sig] = spi;
    return prior;
  }

  /**
   * The current logical SPI for {@code sig}: the last recorded value, or
   * {@code STG_SIG_DFL} when nothing was recorded (the native
   * {@code more_handlers} fill). Out-of-range signi refuse loudly.
   */
  public static synchronized int priorSpi(int sig) {
    checkSig(sig, "priorSpi");
    return table()[sig];
  }

  /**
   * Snapshot of every signo whose logical SPI is {@code spi}, ascending.
   * Used by the exec legs to reset exactly the RTS-recorded dispositions
   * (never a guest disposition installed behind the store's back) before
   * a process image is replaced. A non-SPI value refuses loudly (the
   * {@link #record} gate) and leaves the table unchanged.
   */
  public static synchronized int[] signiWithSpi(int spi) {
    checkSpi(spi, "signiWithSpi");
    int[] live = table();
    int count = 0;
    for (int i = 1; i < live.length; i++) {
      if (live[i] == spi) {
        count++;
      }
    }
    int[] out = new int[count];
    int at = 0;
    for (int i = 1; i < live.length; i++) {
      if (live[i] == spi) {
        out[at++] = i;
      }
    }
    return out;
  }
}
