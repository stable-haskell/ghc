// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;

/** Fixed lifted-result prompt# entry; all suspension state is explicit. */
public final class PromptTagOps {
  private PromptTagOps() {}

  /**
   * Install a tag-bearing return frame, then deliver the action's State# VOID
   * formal through the existing generic application protocol. Validation
   * precedes any stack mutation. A later apply reserve failure retains the
   * complete prompt frame for ordinary explicit unwind; it is never half-built.
   */
  public static int prompt(Fiber f, PromptTag tag, Object action) {
    Objects.requireNonNull(f, "prompt# fiber");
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
}
