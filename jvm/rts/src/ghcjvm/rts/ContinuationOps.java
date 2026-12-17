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

  /**
   * Shared env-rep singletons for the captures built here: every `control0` built one fresh
   * array per capture before. The callees only read the arrays for length
   * (`checkSmallCapture`) and normalize to the shared canonical instance in the flat path,
   * while the array-backed path defensively clones (`Pap.ofN`), so sharing these
   * immutable-intent lanes removes one allocation per capture with no aliasing risk.
   * See Note [B3 Compact Cont Inline Budget] in {@link HsHandle}.
   */
  private static final byte[] ENV_R1 = {Abi.REP_REF};
  private static final byte[] ENV_R2 = {Abi.REP_REF, Abi.REP_REF};

  private static Pap function(ContinuationCapture capture) {
    // The capture is immutable; the env reps ride the shared singletons above.
    // The public function has exactly two remaining formals: REF then VOID.
    return Pap.ofR1(PAP, RESUME, capture, ENV_R1, 2);
  }

  /**
   * Prepare a complete immutable capture and function before raw detachment,
   * then stage handler application outside the matching prompt. Invalid native
   * captures are named target FAULT guards here, not a portable exception oracle.
   * Caller must first materialize its full result-bundle continuation on-stack.
   */
  public static int control0(Fiber f, PromptTag tag, Object handler) {
    Objects.requireNonNull(f, "control0 fiber");
    // Fail closed before prepare/detach: on an unmounted (zero-length) bank
    // the f.r[0] publication below would escape as a raw exception AFTER
    // detach had already popped the captured slice (INV-STACK-002).
    if (f.r == null || f.r.length < 1) {
      return enterBadBank(f, "control0 requires a mounted register bank");
    }
    // Null tags fail closed before handler admission, mirroring the
    // PromptTagOps.prompt order (tag, then action). The fault text repeats
    // ContinuationCapture.prepare's contract verbatim; the triad pins both
    // so the two compositions can never drift apart silently.
    if (tag == null) {
      return f.fault("control0 capture rejected: invalid tag or masking state");
    }
    if (!applicable(handler)) {
      return f.fault("control0 requires an applicable handler");
    }
    final ContinuationCapture capture;
    try {
      capture = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      return control0Rejected(f, rejected);
    }
    Pap continuation = function(capture); // all payload/env allocation precedes detach
    // One rooted Pap carries both live values at the unmask poll. Its env uses
    // the existing Pap edge protocol, with no separate administrative carrier.
    Pap work = Pap.ofR2(PAP, HANDLER_WORK, handler, continuation, ENV_R2, 1);
    try {
      capture.detach(f);
    } catch (IllegalStateException ownerChanged) {
      // Totality (INV-QUAL-004): a primop status entry never lets a Java
      // exception escape into the dispatcher. Detach validates before it
      // commits on the flat path, so a refusal here (a stack mutated
      // between prepare and detach) is a clean target FAULT with the
      // owner's own diagnostic text.
      return f.fault(ownerChanged.getMessage());
    }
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
    // Before restore(): a short bank must refuse with the live stack intact,
    // never after restore has committed the slice and r[0] staging faults.
    if (f.r == null || f.r.length < 1) {
      return enterBadBank(f, "continuation resume requires a mounted register bank");
    }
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
      // Per-stage register-slice bounds: a short/unmounted bank fails
      // closed with a naming FAULT, never a raw ArrayIndexOutOfBounds.
      if (label == 0) {
        if (f.r == null || f.r.length < 2) {
          return enterBadBank(f, "continuation function requires a mounted register bank");
        }
        if (!(f.r[0] instanceof ContinuationCapture capture)) {
          return f.fault("continuation function has no capture environment");
        }
        return resume(f, capture, f.r[1]);
      }
      if (label == 1) {
        if (f.r == null || f.r.length < 1) {
          return enterBadBank(f, "continuation handler stage requires a mounted register bank");
        }
        if (!(f.r[0] instanceof Pap work) || work.fun != HANDLER_WORK
            || work.refCount() != 2) {
          return f.fault("continuation handler stage has no rooted work");
        }
        return applyHandler(f, work.refAt(0), work.refAt(1));
      }
      if (label == 2) {
        if (f.r == null || f.r.length < 1) {
          return enterBadBank(f, "continuation action stage requires a mounted register bank");
        }
        Object action = f.r[0];
        f.clearResultBank();
        return Apply.applyVoid(f, action);
      }
      if (label == 3) {
        if (f.r == null || f.r.length < 2) {
          return enterBadBank(f, "continuation handler work requires a mounted register bank");
        }
        return applyHandler(f, f.r[0], f.r[1]);
      }
      return enterBadLabel(f, label);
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

  /**
   * Cold fault arms for the hot entries above: the `control0`/`resume`/`Enter.run`
   * dispatchers hold no string-concat or exception-detail sites; only these helpers
   * assemble failure text. See Note [B3 Stack-Continuation Inline Budget].
   */
  private static int control0Rejected(Fiber f, ContinuationCapture.Rejected rejected) {
    return f.fault("control0 capture rejected: " + rejected.getMessage());
  }

  private static int enterBadLabel(Fiber f, int label) {
    return f.fault("invalid continuation stage label " + label);
  }

  private static int enterBadBank(Fiber f, String message) {
    return f.fault(message);
  }

  private static int applyHandler(Fiber f, Object handler, Object continuation) {
    // Validate before reserve/push: a forged stage (null or non-applicable
    // handler ref) must fault with the explicit stack untouched, never with
    // a void apply frame already pushed (INV-STACK-002).
    if (!applicable(handler)) {
      return f.fault("continuation handler requires an applicable handler");
    }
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
