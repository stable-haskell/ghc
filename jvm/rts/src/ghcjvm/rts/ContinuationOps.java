// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;

/**
 * Runtime-only reusable continuation preparation. Not registered control0#.
 * No entry assumes a single result lane: restored return frames own the result
 * geometry, including VOID, mixed words/references and raw FP/vector values.
 */
public final class ContinuationOps {
  private ContinuationOps() {}

  private static final Enter CODE = new Enter();
  // Hidden environment REF + visible action REF + visible State# VOID.
  private static final Info RESUME = Info.blockWithFormal(CODE, 0, Abi.FUNCTION,
      "<continuation-apply>", 0, 2, 3, 0, 0);
  private static final Info PAP = Pap.descriptor("<continuation>");
  // These are instruction-pointer stages, not pushed return frames. All live
  // work is in the declared REF bank before a mask change/dispatcher bounce.
  private static final Info HANDLER = Info.block(CODE, 1, Abi.RETURN_POINT,
      "<continuation-handler>", 0, 1, 0, 0);
  private static final Info ACTION = Info.block(CODE, 2, Abi.RETURN_POINT,
      "<continuation-action>", 0, 1, 0, 0);
  private static final Info HANDLER_WORK = Info.blockWithFormal(CODE, 3, Abi.FUNCTION,
      "<continuation-handler-work>", 0, 2, 3, 0, 0);

  private static boolean applicable(Object value) {
    return value instanceof Pap || value instanceof Thunk
        || value instanceof Info info && info.kind == Abi.FUNCTION && info.code != null;
  }

  private static Pap function(ContinuationCapture capture) {
    // The capture is immutable; ordinary Pap construction copies the env.
    // The public function has exactly two remaining formals: REF then VOID.
    return new Pap(PAP, RESUME, new long[0], new Object[] {capture},
        new byte[] {Abi.REP_REF}, 2);
  }

  /**
   * Prepare a complete immutable capture and function before raw detachment,
   * then stage handler application outside the matching prompt. Invalid native
   * captures are named target FAULT guards here, not a portable exception oracle.
   * Caller must first materialize its full result-bundle continuation on-stack.
   */
  public static int control0(Fiber f, PromptTag tag, Object handler) {
    Objects.requireNonNull(f, "control0 fiber");
    if (!applicable(handler)) {
      return f.fault("control0 requires an applicable handler");
    }
    final ContinuationCapture capture;
    try {
      capture = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      return f.fault("control0 capture rejected: " + rejected.getMessage());
    }
    Pap continuation = function(capture); // all payload/env allocation precedes detach
    // One rooted Pap carries both live values at the unmask poll. Its env uses
    // the existing Pap edge protocol, with no separate administrative carrier.
    Pap work = new Pap(PAP, HANDLER_WORK, new long[0], new Object[] {handler, continuation},
        new byte[] {Abi.REP_REF, Abi.REP_REF}, 1);
    capture.detach(f);
    f.clearResultBank();
    f.r[0] = work;
    f.next = HANDLER;
    if (capture.adjustsMask()) {
      f.mask = capture.maskOnAbort();
    }
    // In particular UNMASKED must poll pending async before invoking even a
    // thunk handler. Do not call Apply or enter a thunk in this Java frame.
    return Abi.CONTINUE;
  }

  /** Restore fresh stack storage and stage the supplied State# action. */
  public static int resume(Fiber f, ContinuationCapture capture, Object action) {
    Objects.requireNonNull(f, "continuation fiber");
    if (capture == null || !applicable(action)) {
      return f.fault("continuation requires a capture and applicable action");
    }
    int status = capture.restore(f);
    if (status != Abi.CONTINUE) {
      return status;
    }
    f.clearResultBank();
    f.r[0] = action;
    f.next = ACTION;
    if (capture.adjustsMask()) {
      f.mask = capture.maskOnResume();
    }
    // Dispatcher polls with the restored stack, declared action REF and new
    // mask before the supplied action can run. No Java frame carries state.
    return Abi.CONTINUE;
  }

  private static final class Enter extends Code {
    @Override public int run(int label, Fiber f) {
      if (label == 0) {
        if (!(f.r[0] instanceof ContinuationCapture capture)) {
          return f.fault("continuation function has no capture environment");
        }
        return resume(f, capture, f.r[1]);
      }
      if (label == 1) {
        if (!(f.r[0] instanceof Pap work) || work.fun != HANDLER_WORK
            || work.refs.length != 2) {
          return f.fault("continuation handler stage has no rooted work");
        }
        return applyHandler(f, work.refs[0], work.refs[1]);
      }
      if (label == 2) {
        Object action = f.r[0];
        f.clearResultBank();
        return Apply.applyVoid(f, action);
      }
      if (label == 3) {
        return applyHandler(f, f.r[0], f.r[1]);
      }
      return f.fault("invalid continuation stage label " + label);
    }

    @Override public Info info(int label) {
      return switch (label) {
        case 0 -> RESUME;
        case 1 -> HANDLER;
        case 2 -> ACTION;
        case 3 -> HANDLER_WORK;
        default -> throw new IllegalArgumentException("continuation stage label " + label);
      };
    }
  }

  private static int applyHandler(Fiber f, Object handler, Object continuation) {
    // Handler receives REF continuation and State# VOID. The ordinary apply
    // frame also handles a lazy or undersaturated handler correctly.
    if (!f.reserve(0, 1)) {
      return f.reserveFailed();
    }
    f.pushInfo(ApplyFrame.voidFrame());
    f.clearResultBank();
    return Apply.applyRef(f, handler, continuation);
  }
}
