// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Unregistered control0# lowering with the actual normalized result bundle.
 * Shared result-bundle admission, registration and capture tracing are separate
 * adoption requirements; this family deliberately supplies no fixed Spec.
 */
public final class ContinuationFamily implements PrimopFamilySpi {
  // Independent descriptors avoid a Codegen/family class-initialization cycle.
  // The tag and op-facade classes named here must stay on the Loader's
  // runtime allowlist (See Note [Continuation classes on the Loader
  // allowlist] in Loader).
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_TAG = ClassDesc.of("ghcjvm.rts.PromptTag");
  // The missing-prompt raise lives in PromptTagOps, not the capture
  // engine (See Note [Missing-prompt raise for control0#] in PromptTagOps).
  // The descriptor is unchanged: PromptTagOps.control0 takes
  // (Fiber, PromptTag, Object).
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.PromptTagOps");
  private static final MethodTypeDesc MT_CONTROL =
      MethodTypeDesc.of(CD_int, CD_FIBER, CD_TAG, CD_Object);
  private static final Map<String, Handler> HANDLERS =
      Map.of("control0#", ContinuationFamily::emitControl);
  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      "control0#", (cb, args, results) -> {
        throw new IllegalStateException("control0# must be emitted by Codegen");
      });

  /**
   * B3-CODEGEN-STACK: the control-effect set is frozen, so one static
   * instance serves every query instead of a fresh {@code Set.of} per call.
   */
  private static final Set<String> CONTROL_EFFECTS = Set.of("control0#");

  @Override public String id() { return "continuation"; }
  @Override public Map<String, Handler> handlers() { return HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return HANDLERS.keySet(); }
  @Override public Set<String> controlEffects() { return CONTROL_EFFECTS; }

  /** B3-CODEGEN-STACK cold arm: bundle refusal construction lives off the hot path. */
  private static Codegen.Failure failControlTail() {
    return new Codegen.Failure("tail has no fixed result bundle");
  }

  /** B3-CODEGEN-STACK cold arm: bundle refusal construction lives off the hot path. */
  private static Codegen.Failure failControlNoData() {
    return new Codegen.Failure("control0#: multi-value case without a data alternative");
  }

  /** B3-CODEGEN-STACK cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failControlArity() {
    return new Codegen.Failure("control0# expects three logical arguments");
  }

  /** B3-CODEGEN-STACK cold arm: slot refusal construction lives off the hot path. */
  private static Codegen.Failure failControlSlot() {
    return new Codegen.Failure("control0# expects allocated tag and handler slots");
  }

  /** B3-CODEGEN-STACK cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failControlLane() {
    return new Codegen.Failure("control0# expects concrete normalized result lanes");
  }

  /** B3-CODEGEN-STACK cold arm: range refusal construction lives off the hot path. */
  private static Codegen.Failure failControlRange() {
    return new Codegen.Failure("control0# result bundle exceeds registers per bank");
  }

  /** B3-CODEGEN-STACK cold arm: bundle refusal construction lives off the hot path. */
  private static Codegen.Failure failControlBundle() {
    return new Codegen.Failure("control0# result bundle differs from its continuation");
  }

  /** B3-CODEGEN-STACK cold arm: state refusal construction lives off the hot path. */
  private static Codegen.Failure failControlState() {
    return new Codegen.Failure("control0# expects a zero-width State# argument");
  }

  /** B3-CODEGEN-STACK cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failControlTag() {
    return new Codegen.Failure("control0# expects reference-lane tag and handler locals");
  }

  /**
   * B3-CODEGEN-STACK cold arm: result-bundle validation (lane legality,
   * register-bank range, continuation agreement) lives off the hot path.
   * The bundle check runs once per site with one call and no allocation.
   */
  private static void checkControlBundle(OpE op, Codegen.Cont k) throws Codegen.Failure {
    int words = 0;
    int refs = 0;
    for (Rep rep : op.resultReps()) {
      if (rep.isVoid() || rep.equals(Rep.BOXED)) {
        throw failControlLane();
      }
      if (rep.isRef()) {
        refs++;
      } else {
        words++;
      }
    }
    if (words > Abi.REGISTER_CAPACITY || refs > Abi.REGISTER_CAPACITY) {
      throw failControlRange();
    }
    if (!(k instanceof Codegen.Tail) && !op.resultReps().equals(receiver(k))) {
      throw failControlBundle();
    }
  }

  /**
   * B3-CODEGEN-STACK cold arm: the zero-width {@code State#} declaration
   * check lives off the hot path; the position is erased, so only the
   * validation runs.
   */
  private static void checkControlState(OpE op, Codegen.Method m) throws Codegen.Failure {
    Arg state = op.args().get(2);
    if (!(state instanceof VarArg va) || m.locals.containsKey(va.id().key())
        || (va.id().isLocal() && !m.zeroWidth.contains(va.id().key()))) {
      throw failControlState();
    }
  }

  /** Same receiver-shape derivation as Codegen's frozen valueReps contract. */
  private static List<Rep> receiver(Codegen.Cont k) throws Codegen.Failure {
    return switch (k) {
      case Codegen.Tail t -> throw failControlTail();
      case Codegen.ToBlock tb -> tb.valueReps();
      case Codegen.Scrut s -> {
        CaseE c = s.caseE();
        if (c.alts().isEmpty() || !c.altType().t().equals("multi")) {
          yield c.binder().reps();
        }
        Alt alt = c.alts().getLast();
        if (!alt.c().equals("data")) {
          throw failControlNoData();
        }
        List<Rep> reps = new ArrayList<>();
        for (Binder b : alt.binders()) {
          reps.addAll(b.reps());
        }
        yield reps;
      }
    };
  }

  private static void emitControl(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    // Null lanes fail closed with the arity refusal instead of escaping as a
    // raw NullPointerException (INV-STACK-002: an ill-formed control0# site
    // never reaches emission).
    if (op == null || op.op() == null || op.args() == null || op.resultReps() == null
        || !"primop".equals(op.op().k()) || !"control0#".equals(op.op().name())
        || op.args().size() != 3
        || op.args().get(0) == null || op.args().get(1) == null || op.args().get(2) == null) {
      throw failControlArity();
    }
    // Normalized results omit State#/VOID; [] is a real zero-lane result.
    // BOXED is the Spec levity placeholder, not a concrete producer result.
    // Prior Reader/Admission checks own exact logical types, including an
    // external zero-width declaration. The frozen SPI exposes local VOID proof
    // and physical lane kinds, not the external declaration table.
    checkControlBundle(op, k);
    checkControlState(op, m);
    Codegen.Val tag = ctx.argVal(op.args().get(0), m);
    Codegen.Val handler = ctx.argVal(op.args().get(1), m);
    if (tag == null || handler == null
        || !tag.ref() || tag.local() == null || !handler.ref() || handler.local() == null) {
      throw failControlTag();
    }
    // The two aload slots below must name allocated method locals: a
    // negative or past-the-frame slot would otherwise emit a corrupt
    // classfile (or a verifier refusal far from this site) instead of a
    // fail-closed Codegen.Failure at the offending control0#.
    if (tag.local().slot() < 0 || handler.local().slot() < 0
        || tag.local().slot() >= m.next || handler.local().slot() >= m.next) {
      throw failControlSlot();
    }
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("control0#", 256);
    // Capture must see the entire enclosing receiver and its saved live banks.
    // Tail calls retain their caller's existing frame; no fixed receiver is
    // invented. Non-tail frames use the exact bundle checked above.
    ctx.pushReturnFrameIfNeeded(k, m);
    m.cb.aload(1);
    m.cb.aload(tag.local().slot());
    m.cb.checkcast(CD_TAG);
    m.cb.aload(handler.local().slot());
    m.cb.invokestatic(CD_OPS, "control0", MT_CONTROL);
    m.cb.ireturn();
  }
}
