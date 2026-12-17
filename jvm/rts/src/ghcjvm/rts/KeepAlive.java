// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Retains a boxed operand on the explicit Haskell stack while applying an
 * action to its one void State formal. The admitted action returns one lifted
 * reference; the operand is neither cast nor entered.
 *
 * <p>Reachability classification (ADR 0019): CODE and FRAME are immutable
 * administration with no guest backreferences. CODE has no instance fields;
 * FRAME describes that stateless code. The operand resides only in the
 * existing semantic stack payload, or its existing asynchronous FrameSnap.
 * Normal return and synchronous unwind remove that payload. Asynchronous
 * UPDATE may transfer it to an ApStack. A FAULT retains the existing stack
 * for owner cleanup and diagnostics; this helper promises no prompt release.
 */
public final class KeepAlive extends Code {
  private KeepAlive() {}

  private static final KeepAlive CODE = new KeepAlive();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<keepalive>", 0, 1, 0, 1);

  /** Install the root before the existing application path can suspend. */
  public static int apply(Fiber f, Object kept, Object action) {
    if (f == null) {
      throw new IllegalStateException("REFUSED: keepAlive with null Fiber");
    }
    if (!f.reserve(0, 2)) {
      return f.reserveFailed();
    }
    f.pushR(kept);
    f.pushInfo(FRAME);
    int expectedDepth = f.stackDepthRefs();
    int st = Apply.applyVoid(f, action);
    // Wave 30G: inline fast path. When the action completed directly across
    // applyVoid (st == RETURN), our own FRAME is still the top frame at the
    // exact post-push ref depth (excluding inner ApplyFrame/UnderflowFrame
    // returns), no async/checking/alloc-limit boundary is armed
    // (drainGateOpen), and fuel remains, pop the keeper frame inline and
    // answer RETURN: the Dispatcher bounce into KeepAlive.run is elided.
    if (st == Abi.RETURN
        && f.stackDepthRefs() == expectedDepth
        && f.topInfo() == FRAME
        && Apply.drainGateOpen(f)
        && f.fuel > 1) {
      f.popR(); // FRAME
      Object retained = f.popR();
      java.lang.ref.Reference.reachabilityFence(retained);
      --f.fuel;
      return Abi.RETURN;
    }
    return st;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR(); // frame Info
    f.popR(); // retained operand
    return Abi.RETURN;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
