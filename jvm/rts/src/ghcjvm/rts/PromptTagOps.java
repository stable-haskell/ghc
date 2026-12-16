// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;

/**
 * Fixed lifted-result prompt# entry; all suspension state is explicit.
 *
 * <p>Also owns the {@code control0#} missing-prompt raise (See Note
 * [Missing-prompt raise for control0#]): the only capture engine stays
 * {@code ContinuationOps.control0}, which this entry delegates to before
 * converting exactly the missing-prompt fault into the GHC raise.
 */
public final class PromptTagOps {
  private PromptTagOps() {}

  /*
   * Note [Missing-prompt raise for control0#]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * GHC raises when capture finds no matching prompt: `stg_control0zh_ll`
   * jumps to `stg_raisezh(noMatchingContinuationPrompt)` (see Note [When
   * capturing the continuation fails] in Continuation.c), so the
   * `cont_missing_prompt_err` program dies with exit 1 and
   * `prog: Uncaught exception
   * ghc-internal:GHC.Internal.Control.Exception.Base.NoMatchingContinuationPrompt:`
   * followed by
   * `GHC.Internal.Exts.control0#: no matching prompt in the current continuation`.
   * The lane engine instead reports every capture rejection as a fault
   * (`ContinuationOps.control0Rejected`: exit 4, invisible to `catch#`).
   *
   * <p>This entry delegates to the canonical engine first and converts
   * the capture-failure faults into the GHC raise. `prepare` is a
   * read-only classification phase: on rejection the engine has mutated
   * nothing (no Pap, no detach, no staging), so clearing the fault and
   * raising unwinds the intact stack exactly like a native raise. The
   * canonical `ContinuationCapture.prepare` stays the single
   * stack-walking authority: identity (`==`) tag equality and
   * segment-link/underflow traversal are classified there, never
   * reimplemented here. Converted faults are exactly the two shapes that
   * mean "no prompt matched": the empty-stack `"no matching prompt"`
   * and the underflow/barrier `"capture barrier before matching prompt"`
   * (a `STOP` bottom, a wrong tag scanned past its delimiter, or an
   * update/STM barrier above the prompt — native
   * `captureContinuationAndAbort` returns NULL for all three failure
   * classes and `stg_control0zh_ll` raises the same exception). Corrupt
   * geometry, dangling payload, and invalid tag/masking faults keep the
   * engine classification: corruption has no defined Haskell semantics,
   * and contract violations stay faults. The composed fault texts are
   * pinned by the `test_pixel_w185_continuations_triad` regression leg,
   * so any engine recomposition fails loudly instead of silently
   * restoring the fault.
   *
   * <p>The engine raises a private marker. A compiled Haskell catch
   * resolves its identity to the linked noMatchingContinuationPrompt
   * CAF so the handler receives a real SomeException. The display name
   * remains available to TopHandler in standalone RTS sessions.
   *
   * <p>Cost: zero on the success path (one engine call, no extra scan,
   * no slice-pool disturbance); the conversion runs only on the already
   * faulted missing-prompt trajectory.
   */

  /**
   * Install a tag-bearing return frame, then deliver the action's State# VOID
   * formal through the existing generic application protocol. Validation
   * precedes any stack mutation. A later apply reserve failure retains the
   * complete prompt frame for ordinary explicit unwind; it is never half-built.
   */
  public static int prompt(Fiber f, PromptTag tag, Object action) {
    Objects.requireNonNull(f, "prompt# fiber");
    // Before any push: an unmounted (zero-length) bank would fault raw
    // inside the apply staging after the delimiter was already pushed.
    if (f.r == null || f.r.length < 1) {
      return promptBadBank(f);
    }
    if (tag == null) {
      return f.fault("prompt# requires a PromptTag");
    }
    if (!(action instanceof Thunk) && !(action instanceof Pap)
        && !(action instanceof Info info && info.kind == Abi.FUNCTION && info.code != null)) {
      return f.fault("prompt# requires an applicable lifted action");
    }
    if (!f.reserve(0, 2)) {
      return f.reserveFailed();
    }
    // W13-0: pushing the first PromptFrame ends no-prompts speculation at a
    // global safepoint (idempotent; validation and reserve passed, so the
    // prompt frame below is definitely published).
    RtsSwitchPoints.invalidateNoPrompts();
    f.pushR(tag);
    f.pushInfo(PromptFrame.frame());
    // The caller's live continuation is already on the explicit stack. In
    // particular, thunk/formal-0 application must not carry stale caller REF
    // arguments into a zero-reference thunk/function body. Apply installs
    // the action's actual argument bank before the next dispatch boundary.
    f.clearResultBank();
    return Apply.applyVoid(f, action);
  }

  /**
   * The {@code control0#} entry emitted by {@code ContinuationFamily}
   * (See Note [Missing-prompt raise for control0#]).
   *
   * <p>Delegates to the canonical engine, converting the two
   * no-prompt-matched faults into the GHC raise. Every other status,
   * including handler-applicability and corrupt-geometry faults, passes
   * through unchanged.
   */
  public static int control0(Fiber f, PromptTag tag, Object handler) {
    int status = ContinuationOps.control0(f, tag, handler);
    if (status == Abi.FAULT && isNoPromptMatched(f.faultMessage())) {
      // The engine rejected before any stack mutation (See Note
      // [Missing-prompt raise for control0#]), so clearing the fault and
      // raising unwinds the intact stack exactly like a native raise.
      f.clearFault();
      return raiseNoMatchingPrompt(f);
    }
    return status;
  }

  /** Cold short-bank refusal for {@link #prompt}: outlined off the hot entry. */
  private static int promptBadBank(Fiber f) {
    return f.fault("prompt# requires a mounted register bank");
  }

  /** Cold GHC raise (See Note [Missing-prompt raise for control0#]). */
  private static int raiseNoMatchingPrompt(Fiber f) {
    return f.raiseUser(NO_MATCHING_PROMPT);
  }

  /**
   * True for exactly the two engine fault compositions that mean "no
   * prompt matched" (See Note [Missing-prompt raise for control0#]).
   * Pinned by the `test_pixel_w185_continuations_triad` regression leg;
   * any engine recomposition fails loudly there instead of silently
   * restoring the fault on this path.
   */
  private static boolean isNoPromptMatched(String fault) {
    return MISSING_PROMPT_FAULT.equals(fault) || CAPTURE_BARRIER_FAULT.equals(fault);
  }

  /** The engine's composed empty-stack missing-prompt fault. */
  private static final String MISSING_PROMPT_FAULT =
      "control0 capture rejected: no matching prompt";

  /** The engine's composed underflow/barrier missing-prompt fault. */
  private static final String CAPTURE_BARRIER_FAULT =
      "control0 capture rejected: capture barrier before matching prompt";

  /**
   * Raise-only {@code NoMatchingContinuationPrompt} placeholder. The info
   * name carries the exact GHC two-line display for the existing
   * {@code TopHandler.display} {@code Con} fallback; the info is never
   * installed as a frame, entered, or decoded (See Note [Missing-prompt
   * raise for control0#]).
   */
  private static final Info NO_MATCH_INFO = Info.constructor(
      "ghc-internal:GHC.Internal.Control.Exception.Base.NoMatchingContinuationPrompt:\n\n"
          + "GHC.Internal.Exts.control0#: no matching prompt in the current continuation",
      1, new byte[0]);

  private static final Con NO_MATCHING_PROMPT = new Con.C0(NO_MATCH_INFO);

  // See Note [Missing-prompt raise for control0#]. Match the singleton,
  // never a user constructor with a similar info table or display name.
  static boolean isMissingPromptException(Object value) {
    return value == NO_MATCHING_PROMPT;
  }
}
