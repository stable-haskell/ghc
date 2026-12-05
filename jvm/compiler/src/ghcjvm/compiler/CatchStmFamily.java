// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.compiler.Jstg.OpE;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code catchstm} family (Goal 0028 R5): the {@code catchSTM#} handler.
 * Shape and emission mirror {@link StmFamily}'s {@code catchRetry#} (two
 * reference-lane closures plus the zero-width state token; push the frame,
 * enter the first closure). The runtime frame validates-and-merges the child
 * transaction on return and invokes the handler in the parent transaction on a
 * synchronous raise, with no mask transition.
 *
 * <p>Registration ({@code Spec}, {@code Primops}, admission, dispatch) stays
 * integrator-owned: this class is driven directly until then.
 */
public final class CatchStmFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "catchstm";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("catchSTM#", CatchStmFamily::emitCatchStm);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_CATCH_STM_FRAME = ClassDesc.of("ghcjvm.rts.CatchStmFrame");

  /**
   * B3 precomputed descriptors: the handler below built these per emission
   * (frame push plus the reserve-failed call on every site). The call
   * shapes are frozen by the RTS frame signatures, so the constants are
   * shared with zero behavior change.
   */
  private static final MethodTypeDesc MT_CATCH_PUSH = MethodTypeDesc.of(
      CD_boolean, EmitterSupport.CD_FIBER, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_RESERVE_FAILED = MethodTypeDesc.of(CD_int);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("catchSTM# must be emitted by Codegen");
    };
    out.put("catchSTM#", codegenOwned);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return HANDLERS.keySet();
  }

  /**
   * B3-CODEGEN-CLOSURE: the control-effect set is frozen, so one static
   * instance serves every query instead of a fresh {@code Set.of} per call.
   */
  private static final Set<String> CONTROL_EFFECTS = Set.of("catchSTM#");

  @Override
  public Set<String> controlEffects() {
    return CONTROL_EFFECTS;
  }

  /** B3 cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failCatchArity() {
    return new Codegen.Failure("catchSTM# expects action, handler, and State# arguments");
  }

  /** B3 cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failCatchLane() {
    return new Codegen.Failure("catchSTM# expects reference-lane action and handler locals");
  }

  /**
   * {@code catchSTM# action handler s}: push {@link ghcjvm.rts.CatchStmFrame},
   * enter {@code action}; on a synchronous raise abort the child and enter
   * {@code handler} applied to the exception (saturated Spec shape).
   */
  private static void emitCatchStm(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    if (op.args().size() != 3) {
      throw failCatchArity();
    }
    Codegen.Val action = ctx.argVal(op.args().get(0), m);
    Codegen.Val handler = ctx.argVal(op.args().get(1), m);
    if (!action.ref() || action.local() == null || !handler.ref() || handler.local() == null) {
      throw failCatchLane();
    }
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("catchSTM#", 192);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(action.local().slot());
    cb.aload(handler.local().slot());
    cb.invokestatic(CD_CATCH_STM_FRAME, "push", MT_CATCH_PUSH);
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MT_RESERVE_FAILED);
    cb.ireturn();
    cb.labelBinding(ok);
    ctx.enterNullary(action.local().slot(), m);
  }
}
