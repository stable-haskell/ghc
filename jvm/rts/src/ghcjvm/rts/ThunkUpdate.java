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
      return refuseAsync(f);
    }
    // B3 (See Note [B3 Thunk Entry Indirection Collapse] in Thunk): the
    // single checked two-slot pop shared with the normal-return path
    // (identical clearing, identical underflow behavior, same Slot-12
    // live-update decay inside) instead of two popRs plus a manual decay
    // call — one stack pass on the raise-settlement path.
    Object raw = f.popThunkUpdatee();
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
      //
      // S6: SPACE_LEAK reverts for the same reason. The limit abort is a
      // target-defined synchronous choice: the over-limit claim never
      // publishes a blackhole, and every enclosing update frame met by the
      // unwind reverts to UNEVALUATED (waking waiters to retry) instead of
      // installing a permanent re-raise closure. Re-forcing any enclosing
      // thunk — or CAF — at a higher limit (or disarmed) re-runs the body
      // cleanly; re-forcing at the same armed limit raises the same
      // deterministic failure again by re-execution, never by a stored
      // poison pill. No wedged blackholes; the oracle stays exact.
      // W289 single-entry update elision (See Note [W289 Fused Scalar
      // Publish-Enter and Settled-Con Peek] in Thunk): a SingleEntry
      // updatee never claimed a blackhole and its publishRaise /
      // revertBlackhole arms change no slot state (clearEnv-only /
      // empty; SingleEntry.enter already cleared the environment), so
      // the raise settlement skips both calls and returns RAISE with
      // f.raised untouched, exactly as the generic arms left it.
      if (thunk instanceof Thunk.SingleEntry) {
        return Abi.RAISE;
      }
      String unwindTag = f.raised == null ? null : f.raised.tag();
      // W287 monomorphic fastpath: HsException tags are the published
      // constants (thrown with the constant String itself), so an
      // identity hit settles the common revert arms without an
      // equals scan; equal-but-distinct tag strings keep the exact
      // equals verdict bit-for-bit.
      if (f.raised != null
          && unwindTag != HsException.STACK_OVERFLOW
          && !HsException.STACK_OVERFLOW.equals(unwindTag)
          && unwindTag != HsException.SPACE_LEAK
          && !HsException.SPACE_LEAK.equals(unwindTag)) {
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
    // W287 single-poll fastpath: gating on isEnabledFast here and then
    // calling peekForceAttribution (which re-checks isEnabledFast)
    // paid two MutableCallSite invokeExact polls per update. Peek
    // itself returns the UNTRACKED singleton whenever disabled or
    // untracked, and completeForceAttribution treats UNTRACKED as a
    // no-op, so one peek plus an identity skip below is verdict-
    // identical with a single poll on every update.
    CausalJfrTelemetry.ForceAttribution attr =
        CausalJfrTelemetry.peekForceAttribution(f);
    // Wave 9-5: one checked two-slot pop for the (updatee, Info) pair —
    // half the stack traffic of two popRs with identical clearing.
    Object raw = f.popThunkUpdatee();
    if (!(raw instanceof Thunk thunk)) {
      return refuseNoThunk(f);
    }
    // W189-05: a body result identical to its own updatee must raise
    // <<loop>>, never self-publish (see refuseSelfUpdate).
    if (result == thunk) {
      return refuseSelfUpdate(f, thunk);
    }
    // S-publish: publish first so waiters wake without waiting on JFR
    // commit, and so no Throwable inside JFR emission can ever leave a
    // popped-but-unpublished blackhole (ADR 0013 L4).
    // W289 single-entry update elision (See Note [W289 Fused Scalar
    // Publish-Enter and Settled-Con Peek] in Thunk): SingleEntry.publish
    // stores no indirection and wakes no waiters — it only re-clears an
    // environment SingleEntry.enter already cleared — so the normal
    // return skips the virtual publish entirely. The thunk stays
    // UNEVALUATED and r[0] already holds the result, bit-identical to
    // the elided call. The self-update check above still runs first.
    if (!(thunk instanceof Thunk.SingleEntry)) {
      thunk.publish(result);
    }
    if (attr != CausalJfrTelemetry.ForceAttribution.UNTRACKED) {
      CausalJfrTelemetry.completeForceAttribution(f, attr);
    }
    f.r[0] = result;
    return Abi.RETURN;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }

  /**
   * Cold async-entry refusal, outlined (See Note [B3 RTS Stack-Ops Inline Budget]): the sync
   * unwind keeps only the flag test, with a byte-identical diagnostic.
   */
  private static int refuseAsync(Fiber f) {
    return f.fault("UPDATE sync unwind entered during async delivery");
  }

  /**
   * Cold missing-updatee refusal, outlined (See Note [B3 RTS Stack-Ops Inline Budget]): the
   * normal-return path keeps only the type test, with a byte-identical diagnostic.
   */
  private static int refuseNoThunk(Fiber f) {
    return f.fault("UPDATE frame without a Thunk");
  }

  /**
   * Cold self-update refusal (W189-05; outlined to keep {@link #run} under
   * the B3 inline budget): the body returned its own updatee (duplicate
   * self-work: a {@code let x = x}-shaped or hand-built body). Publishing
   * it would install a self-indirection that {@code enter} hands out as a
   * value instead of looping. GHC raises {@code <<loop>>} on self-entry
   * (LOW-1, BH-4): the update frame is already popped, so publish the
   * permanent re-raise directly (what {@link #unwind} does for a body
   * raise) and raise it, instead of a corrupt self-publish.
   * See Note [Thunk Single-Word Claim-Publish-Revert] in Thunk.
   */
  private static int refuseSelfUpdate(Fiber f, Thunk thunk) {
    HsException loop = new HsException(HsException.USER, RtsExceptions.nonTermination());
    thunk.publishRaise(loop);
    return f.raise(loop);
  }
}
