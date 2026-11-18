// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code stm} family (SPEC-GEN S2b, R2): the {@code atomically#}/
 * {@code retry#}/{@code catchRetry#} handlers (moved from
 * {@code Codegen.emitAtomically}/{@code emitRetry}/{@code emitCatchRetry})
 * plus the TVar emitters (moved from {@code Primops}). {@code Primops} keeps
 * the {@code Spec} shapes. Claims: {@code primops/families/stm.json}.
 */
public final class StmFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "stm";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("atomically#", StmFamily::emitAtomically);
    out.put("retry#", (op, k, m, ctx) -> emitRetry(m, ctx));
    out.put("catchRetry#", StmFamily::emitCatchRetry);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_STM = ClassDesc.of("ghcjvm.rts.Stm");
  private static final ClassDesc CD_TVAR = ClassDesc.of("ghcjvm.rts.TVar");
  private static final MethodTypeDesc MT_STM_NEW_TVAR =
      MethodTypeDesc.of(CD_TVAR, CD_Object);
  private static final MethodTypeDesc MT_STM_READ_TVAR =
      MethodTypeDesc.of(CD_Object, EmitterSupport.CD_FIBER, CD_TVAR);
  private static final MethodTypeDesc MT_STM_WRITE_TVAR =
      MethodTypeDesc.of(CD_void, EmitterSupport.CD_FIBER, CD_TVAR, CD_Object);
  private static final MethodTypeDesc MT_STM_READ_TVAR_IO =
      MethodTypeDesc.of(CD_Object, CD_TVAR);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter stmOwned = (cb, a, r) -> {
      throw new IllegalStateException("STM control primop must be emitted by Codegen");
    };
    out.put("atomically#", stmOwned);
    out.put("retry#", stmOwned);
    out.put("catchRetry#", stmOwned);

    out.put("newTVar#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STM, "newTVar", MT_STM_NEW_TVAR);
      cb.astore(r[0]);
    });

    out.put("readTVar#", (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_TVAR);
      cb.invokestatic(CD_STM, "readTVar", MT_STM_READ_TVAR);
      cb.astore(r[0]);
    });

    out.put("writeTVar#", (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_TVAR);
      cb.aload(a[1]);
      cb.invokestatic(CD_STM, "writeTVar", MT_STM_WRITE_TVAR);
    });

    out.put("readTVarIO#", (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_TVAR);
      cb.invokestatic(CD_STM, "readTVarIO", MT_STM_READ_TVAR_IO);
      cb.astore(r[0]);
    });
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

  @Override
  public Set<String> controlEffects() {
    return Set.of("atomically#", "retry#", "catchRetry#");
  }

  /**
   * {@code atomically# action s}: push {@link ghcjvm.rts.AtomicallyFrame}, enter
   * {@code action}. Frame commits on return; STM retry parks or aborts.
   *
   * <p>Wave 29E (mirroring {@code ExceptionFamily.emitCatch}): the
   * continuation frame is pushed first (a no-op for a tail continuation),
   * then {@code AtomicallyFrame.finishInline} completes a synchronous {@link
   * Abi#RETURN} across {@code applyVoid} without a {@code Dispatcher}
   * round trip. {@link Integer#MIN_VALUE} resumes the pushed continuation
   * inline; any other status returns directly (inner-frame {@code RETURN}
   * re-drives the frame, {@code BLOCK} parks, conflict re-enters).
   */
  private static void emitAtomically(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    Codegen.Val action = ctx.argVal(op.args().get(0), m);
    if (!action.ref() || action.local() == null) {
      throw new Codegen.Failure("atomically# expects a reference-lane action local");
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty("atomically#"), 320);
    Codegen cg = m.codegen();
    // Non-tail: push the real continuation frame first (results come from IO registers).
    Codegen.PushedReturnFrame retFrame = cg.pushReturnFrameForInline(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(action.local().slot());
    cb.invokestatic(Codegen.CD_ATOMICALLY_FRAME, "push",
        MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, CD_Object));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    // Wave 29E: record post-push ref depth, then branch on applyVoid status.
    // A direct RETURN pops the atomically frame inline (commit, reenter, or
    // park) and either tails or resumes the pushed continuation frame; an
    // inner ApplyFrame/UnderflowFrame return or any non-RETURN status keeps
    // the exact Dispatcher bounce path.
    Codegen.Local depthSlot = m.alloc(false);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "stackDepthRefs", MethodTypeDesc.of(CD_int));
    cb.istore(depthSlot.slot());
    int stSlot = cg.emitApplyVoidStatus(action.local().slot(), m);
    cb.iload(stSlot);
    cb.ldc(Abi.RETURN);
    Label nonReturn = cb.newLabel();
    cb.if_icmpne(nonReturn);
    cb.aload(1);
    cb.iload(depthSlot.slot());
    cb.invokestatic(Codegen.CD_ATOMICALLY_FRAME, "finishInline",
        MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_int));
    Codegen.Local st2 = m.alloc(false);
    cb.istore(st2.slot());
    cb.iload(st2.slot());
    cb.ldc(Integer.MIN_VALUE);
    Label returnSt2 = cb.newLabel();
    cb.if_icmpne(returnSt2);
    if (retFrame == null) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    } else {
      cg.finishInlineReturnFrame(retFrame, stSlot, k, m);
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    }
    cb.labelBinding(returnSt2);
    cb.iload(st2.slot());
    cb.ireturn();
    cb.labelBinding(nonReturn);
    cb.iload(stSlot);
    cb.ireturn();
  }

  /** {@code retry# s}: mark txn + raise {@link ghcjvm.rts.HsException#STM_RETRY}. */
  private static void emitRetry(Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    ClassLimits.requireMethodCode(ctx.ownerPretty("retry#"), 32);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.invokestatic(Codegen.CD_STM, "retry", MethodTypeDesc.of(CD_int, Codegen.CD_FIBER));
    cb.ireturn();
  }

  /**
   * {@code catchRetry# left right s}: push {@link ghcjvm.rts.CatchRetryFrame},
   * enter left; on STM retry enter right (saturated Spec shape).
   *
   * <p>Wave 29E (mirroring {@code emitAtomically} above): the continuation
   * frame is pushed first (a no-op for a tail continuation), then {@link
   * ghcjvm.rts.CatchRetryFrame#finishInline} merges a synchronous {@link
   * Abi#RETURN} of the left branch without a {@code Dispatcher} round trip.
   */
  private static void emitCatchRetry(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    Codegen.Val left = ctx.argVal(op.args().get(0), m);
    Codegen.Val right = ctx.argVal(op.args().get(1), m);
    if (!left.ref() || left.local() == null || !right.ref() || right.local() == null) {
      throw new Codegen.Failure("catchRetry# expects reference-lane left and right locals");
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty("catchRetry#"), 320);
    Codegen cg = m.codegen();
    // Non-tail: push the real continuation frame first (results come from IO registers).
    Codegen.PushedReturnFrame retFrame = cg.pushReturnFrameForInline(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(left.local().slot());
    cb.aload(right.local().slot());
    cb.invokestatic(Codegen.CD_CATCH_RETRY_FRAME, "push",
        MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, CD_Object, CD_Object));
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok);
    // Wave 29E: record post-push ref depth, then branch on applyVoid status.
    // A direct RETURN merges the child transaction inline and either tails
    // or resumes the pushed continuation frame; an inner ApplyFrame/
    // UnderflowFrame return or any non-RETURN status keeps the exact
    // Dispatcher bounce path.
    Codegen.Local depthSlot = m.alloc(false);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "stackDepthRefs", MethodTypeDesc.of(CD_int));
    cb.istore(depthSlot.slot());
    int stSlot = cg.emitApplyVoidStatus(left.local().slot(), m);
    cb.iload(stSlot);
    cb.ldc(Abi.RETURN);
    Label nonReturn = cb.newLabel();
    cb.if_icmpne(nonReturn);
    cb.aload(1);
    cb.iload(depthSlot.slot());
    cb.invokestatic(Codegen.CD_CATCH_RETRY_FRAME, "finishInline",
        MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_int));
    Codegen.Local st2 = m.alloc(false);
    cb.istore(st2.slot());
    cb.iload(st2.slot());
    cb.ldc(Integer.MIN_VALUE);
    Label returnSt2 = cb.newLabel();
    cb.if_icmpne(returnSt2);
    if (retFrame == null) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    } else {
      cg.finishInlineReturnFrame(retFrame, stSlot, k, m);
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    }
    cb.labelBinding(returnSt2);
    cb.iload(st2.slot());
    cb.ireturn();
    cb.labelBinding(nonReturn);
    cb.iload(stSlot);
    cb.ireturn();
  }
}
