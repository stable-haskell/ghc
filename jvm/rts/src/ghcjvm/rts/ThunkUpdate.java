// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * UPDATE frame for a claimed thunk (ADR 0013 §4; INV-STACK-002).
 *
 * <p>Stack layout below this Info: one reference slot holding the
 * {@link Thunk}. On return from the body, register {@code r[0]} holds the
 * result; this frame publishes the indirection, restores {@code r[0]}, and
 * returns to the next frame.
 */
public final class ThunkUpdate extends Code {
  private ThunkUpdate() {}

  private static final ThunkUpdate CODE = new ThunkUpdate();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<update>", 0, 1, 0, 1);

  public static Info frame() {
    return FRAME;
  }

  @Override
  public int unwind(Fiber f) {
    if (f.deliveringAsync) {
      // Async packaging is owned by AsyncUnwind; this path is sync-only.
      return f.fault("UPDATE sync unwind entered during async delivery");
    }
    f.popR();
    Object raw = f.popR();
    if (raw instanceof Thunk thunk) {
      // W7-3 (disclosed non-owned touch): a synchronous failure updates the
      // thunk with a re-raise closure (GHC raiseExceptionHelper) instead of
      // reverting it, so the body never re-runs. Owner death still reverts
      // via Fiber.revertOwnedBlackholes. A null raise keeps the old revert.
      //
      // R3-2: STACK_OVERFLOW reverts instead of publishing a re-raise
      // closure. GHC delivers it asynchronously and freezes updatees
      // (Threads.c:579); a permanent re-raise is a regression against base
      // (BlackholeStackOverflowCheck). A ThunkUpdate-local async freeze is
      // unsound: frames above the <update> are already sync-popped when
      // this runs, so the frozen chunk would resume without its
      // continuation (deep case re-forces the untransformed value).
      // Sound freezing needs origin routing (Dispatcher/Fiber), which is
      // out of R3 ownership; the revert (base behavior) is correct for
      // every shape: re-forcing with more stack re-runs the body.
      if (f.raised != null
          && !HsException.STACK_OVERFLOW.equals(f.raised.tag())) {
        thunk.publishRaise(f.raised);
      } else {
        thunk.revertBlackhole();
      }
    }
    return Abi.RAISE;
  }

  @Override
  public int run(int label, Fiber f) {
    Object result = f.r[0];
    // Slice 3: capture the causal attribution before the two-slot pop
    // truncates it (shared helper with the FAST_RUNTIME collapse loop).
    CausalJfrTelemetry.ForceAttribution attr = CausalJfrTelemetry.peekForceAttribution(f);
    // Wave 9-5: one checked two-slot pop for the (updatee, Info) pair —
    // half the stack traffic of two popRs with identical clearing.
    Object raw = f.popThunkUpdatee();
    if (!(raw instanceof Thunk thunk)) {
      return f.fault("UPDATE frame without a Thunk");
    }
    CausalJfrTelemetry.completeForceAttribution(f, attr);
    thunk.publish(result);
    f.r[0] = result;
    return Abi.RETURN;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
