// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Shared exit-request control (Goal 0028 Hello production path).
 *
 * <p>A non-catchable terminal outcome: {@code shutdownHaskellAndExit} and
 * {@code shutdownHaskellAndSignal} publish a {@link Request} on the owning
 * {@link Scheduler} (process-owned, observable even when a child fiber
 * requests exit) and the requesting block returns {@link Abi#EXIT_REQUEST},
 * which the dispatcher and {@code runOne} pass directly to the driver.
 * The outcome is never delivered to Haskell catch/finally, never rewritten
 * to DONE/FAULT/RAISE, and the runtime helper never calls {@code
 * System.exit}, recursively pumps, returns to unreachable code, or unwinds
 * Haskell state. {@link Main} performs the ordered shutdown (fast skips
 * the compiled flush; safe flushes handles, stops IO/scheduler, drains
 * active C finalizers once) and maps the exact requested code; the outer
 * {@code System.exit(run())} stays the process boundary.
 *
 * <p>Re-entry: publication overtakes (a later request replaces an earlier
 * one). Shutdown phases compare identity and abandon remaining cleanup
 * for the latest request: overtake terminates, never first-wins, never
 * ignored, never deadlock, never recursive cleanup.
 *
 * <p>SIGNAL requests stay a real signal terminal kind: the terminal
 * delivers the signal to the process (native {@code exitBySignal}), never
 * a synthesized {@code 128+sig} status. Until the signal-terminal route
 * (reset/unblock/kill) is implemented, the terminal records the explicit
 * dependency and returns an explicit UNSUPPORTED {@code 0xff} stopgap,
 * which must NOT be qualified as native fallback: native {@code 0xff}
 * follows an attempted signal.
 */
public final class RuntimeExitControl {
  private RuntimeExitControl() {}

  /** Terminal kind: process exit with a status, or death by signal. */
  public enum Kind {
    EXIT,
    SIGNAL
  }

  /**
   * An exit request: {@code value} is the exit status (EXIT) or signal
   * number (SIGNAL), {@code fast} skips the safe-shutdown phases.
   */
  public record Request(int value, boolean fast, Kind kind) {
    public Request {
      if (kind == null) {
        throw new NullPointerException("RuntimeExitControl.Request kind");
      }
    }
  }
}
