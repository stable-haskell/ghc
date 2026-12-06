// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code shutdownHaskellAndExit} / {@code shutdownHaskellAndSignal} primop seam
 * (Goal 0028 Hello production path).
 *
 * <p>Pinned C shape ({@code RtsAPI.h}): {@code void shutdownHaskellAndExit(int
 * exitCode, int fastExit)} and {@code void shutdownHaskellAndSignal(int sig, int
 * fastExit)}, both {@code STG_NORETURN}. Both value arguments are signed C
 * {@code int}; both flag arguments are C {@code int} read as boolean (any
 * nonzero value selects the fast path).
 *
 * <p>Frozen-seam contract (integrator-owned, never redefined here):
 * {@link Scheduler#exitRequest} is a public volatile {@link
 * RuntimeExitControl.Request} (a plain volatile store publishes with overtake:
 * a later request replaces an earlier one); {@link Abi#EXIT_REQUEST} is the
 * non-catchable terminal control the dispatcher passes to the driver; {@link
 * RuntimeExitControl.Kind} distinguishes {@code EXIT} from {@code SIGNAL} end
 * to end.
 *
 * <p>This helper publishes exactly one request and returns {@link
 * Abi#EXIT_REQUEST}. It owns no shutdown phase: it never calls {@code
 * System.exit}, never pumps the scheduler, never unwinds Haskell
 * catch/finally frames, never flushes handles, never drains finalizers, and
 * never returns to unreachable code. {@code Main} owns all shutdown phases.
 * SIGNAL stays a real signal terminal kind: the exact signal number is
 * published as-is, never synthesized as {@code 128+sig}.
 *
 * <p>Loud refusals (protocol tripwires, never quiet defaults): a value outside
 * signed C-int range (checked <em>before</em> narrowing, so no wrap or
 * truncation is observable); a null fiber; a fiber with a null scheduler (the
 * request is process-owned-observable and needs its owner — no default
 * scheduler is ever invented). Every refusal names the offending argument.
 */
public final class RuntimeExitOps {
  private RuntimeExitOps() {}

  /**
   * Publish an {@code EXIT} shutdown request carrying {@code code}.
   *
   * @param f the requesting fiber; must be scheduler-bound
   * @param code the process exit code; must fit a signed C {@code int}
   * @param fastFlag any nonzero value selects the fast (unflushed) path
   * @return {@link Abi#EXIT_REQUEST}, always
   */
  public static int shutdownAndExit(Fiber f, long code, long fastFlag) {
    return publish(f, "shutdownHaskellAndExit", "code", code, fastFlag,
        RuntimeExitControl.Kind.EXIT);
  }

  /**
   * Publish a {@code SIGNAL} shutdown request carrying {@code sig} exactly.
   *
   * @param f the requesting fiber; must be scheduler-bound
   * @param sig the signal number, published as-is (never {@code 128+sig});
   *     must fit a signed C {@code int}
   * @param fastFlag any nonzero value selects the fast (unflushed) path
   * @return {@link Abi#EXIT_REQUEST}, always
   */
  public static int shutdownAndSignal(Fiber f, long sig, long fastFlag) {
    return publish(f, "shutdownHaskellAndSignal", "sig", sig, fastFlag,
        RuntimeExitControl.Kind.SIGNAL);
  }

  /**
   * B3 hot-path cold outlining: the three refusal renders live below so
   * {@code publish} carries zero string concatenation. Byte-identical.
   */
  private static int publish(Fiber f, String op, String arg, long value, long fastFlag,
      RuntimeExitControl.Kind kind) {
    if (value < Integer.MIN_VALUE || value > Integer.MAX_VALUE) {
      throw failRange(op, arg, value);
    }
    if (f == null) {
      throw failNullFiber(op);
    }
    Scheduler s = f.scheduler;
    if (s == null) {
      throw failNullScheduler(op);
    }
    s.exitRequest =
        new RuntimeExitControl.Request((int) value, fastFlag != 0L, kind);
    return Abi.EXIT_REQUEST;
  }

  private static IllegalStateException failRange(String op, String arg, long value) {
    return new IllegalStateException(
        "REFUSED " + op + ": " + arg + " out of signed C int range: " + value);
  }

  private static IllegalStateException failNullFiber(String op) {
    return new IllegalStateException(
        "REFUSED " + op + ": null fiber (exit request needs its owning scheduler)");
  }

  private static IllegalStateException failNullScheduler(String op) {
    return new IllegalStateException(
        "REFUSED " + op + ": fiber has null scheduler (exit request is "
            + "process-owned-observable; no default scheduler is invented)");
  }
}
