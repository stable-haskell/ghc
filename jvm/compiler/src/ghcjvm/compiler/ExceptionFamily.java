// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_String;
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
 * The {@code exception} family (SPEC-GEN S2b, R2): the {@code catch#} and
 * {@code mask*} handlers (moved from {@code Codegen.emitCatch}/
 * {@code emitMask}) plus the raise/getMaskingState emitters (moved from
 * {@code Primops}). {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/exception.json}.
 */
public final class ExceptionFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "exception";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("catch#", ExceptionFamily::emitCatch);
    out.put("maskAsyncExceptions#",
        (op, k, m, ctx) -> emitMask(op, k, m, ctx, Abi.MASKED_INTERRUPTIBLE));
    out.put("maskUninterruptible#",
        (op, k, m, ctx) -> emitMask(op, k, m, ctx, Abi.MASKED_UNINTERRUPTIBLE));
    out.put("unmaskAsyncExceptions#", (op, k, m, ctx) -> emitMask(op, k, m, ctx, Abi.UNMASKED));
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_HS_EXCEPTION = ClassDesc.of("ghcjvm.rts.HsException");
  private static final MethodTypeDesc MT_HS_EXCEPTION =
      MethodTypeDesc.of(CD_void, CD_String, CD_Object);
  private static final MethodTypeDesc MT_RAISE = MethodTypeDesc.of(CD_int, CD_HS_EXCEPTION);
  private static final ClassDesc CD_RTS_EXCEPTIONS = ClassDesc.of("ghcjvm.rts.RtsExceptions");
  private static final ClassDesc CD_CON = ClassDesc.of("ghcjvm.rts.Con");
  private static final MethodTypeDesc MT_PLACEHOLDER = MethodTypeDesc.of(CD_CON);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter raiseEmit = (cb, a, r) -> {
      cb.aload(1);
      cb.new_(CD_HS_EXCEPTION);
      cb.dup();
      cb.ldc("user");
      cb.aload(a[0]);
      cb.invokespecial(CD_HS_EXCEPTION, "<init>", MT_HS_EXCEPTION);
      cb.invokevirtual(EmitterSupport.CD_FIBER, "raise", MT_RAISE);
      cb.ireturn();
    };
    out.put("raise#", raiseEmit);
    out.put("raiseIO#", raiseEmit);

    // Raise trio (Goal 0024 P4, C4 §4): fixed-placeholder payload via
    // Fiber.raise -> Abi.RAISE, ireturn, no delivery. Mirrors raise#
    // (thrown payload shape) + tagToEnum OOR (fixed placeholder payload).
    // `a` is empty (the single void arg takes no slot), `r` unused (the
    // control-effect branch passes new int[0]).
    out.put("raiseUnderflow#", (cb, a, r) -> {
      cb.aload(1);
      cb.new_(CD_HS_EXCEPTION);
      cb.dup();
      cb.ldc("user"); // HsException.USER
      cb.invokestatic(CD_RTS_EXCEPTIONS, "underflow", MT_PLACEHOLDER);
      cb.invokespecial(CD_HS_EXCEPTION, "<init>", MT_HS_EXCEPTION);
      cb.invokevirtual(EmitterSupport.CD_FIBER, "raise", MT_RAISE);
      cb.ireturn();
    });
    out.put("raiseOverflow#", (cb, a, r) -> {
      cb.aload(1);
      cb.new_(CD_HS_EXCEPTION);
      cb.dup();
      cb.ldc("user"); // HsException.USER
      cb.invokestatic(CD_RTS_EXCEPTIONS, "overflow", MT_PLACEHOLDER);
      cb.invokespecial(CD_HS_EXCEPTION, "<init>", MT_HS_EXCEPTION);
      cb.invokevirtual(EmitterSupport.CD_FIBER, "raise", MT_RAISE);
      cb.ireturn();
    });
    out.put("raiseDivZero#", (cb, a, r) -> {
      cb.aload(1);
      cb.new_(CD_HS_EXCEPTION);
      cb.dup();
      cb.ldc("user"); // HsException.USER
      cb.invokestatic(CD_RTS_EXCEPTIONS, "divZero", MT_PLACEHOLDER);
      cb.invokespecial(CD_HS_EXCEPTION, "<init>", MT_HS_EXCEPTION);
      cb.invokevirtual(EmitterSupport.CD_FIBER, "raise", MT_RAISE);
      cb.ireturn();
    });

    // catch#: Codegen owns CatchFrame + trampoline emission.
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("catch# must be emitted by Codegen");
    };
    out.put("catch#", codegenOwned);

    // mask*: STG-saturated shape from primops TABLE type_sig + GHC dump
    // (action + State# → (# State#, a #)). Codegen owns MaskFrame install.
    Primops.Emitter maskOwned = (cb, a, r) -> {
      throw new IllegalStateException("mask primop must be emitted by Codegen");
    };
    out.put("maskAsyncExceptions#", maskOwned);
    out.put("maskUninterruptible#", maskOwned);
    out.put("unmaskAsyncExceptions#", maskOwned);

    out.put("getMaskingState#", (cb, a, r) -> {
      cb.aload(1);
      cb.getfield(EmitterSupport.CD_FIBER, "mask", CD_int);
      cb.i2l();
      cb.lstore(r[0]);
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
    return Set.of("raise#", "raiseIO#", "catch#", "maskAsyncExceptions#", "maskUninterruptible#",
        "unmaskAsyncExceptions#", "raiseUnderflow#", "raiseOverflow#", "raiseDivZero#");
  }

  /**
   * {@code catch# io handler s}: push {@link ghcjvm.rts.CatchFrame}, enter {@code io},
   * pop the frame on success; on raise the trampoline applies {@code handler} to the
   * exception (W1.10 / Goal 0007 frame protocol).
   *
   * <p>Stack (bottom→top): optional continuation return frame; handler closure;
   * CatchFrame; pop-catch return point. Success returns through pop-catch into the
   * continuation. Raise unwinds pop-catch then CatchFrame, which installs the trampoline.
   */
  private static void emitCatch(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    Codegen.Val io = ctx.argVal(op.args().get(0), m);
    Codegen.Val handler = ctx.argVal(op.args().get(1), m);
    if (!io.ref() || io.local() == null || !handler.ref() || handler.local() == null) {
      throw new Codegen.Failure("catch# expects reference-lane io and handler locals");
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty("catch#"), 256);

    int trampoline = ctx.catchHandlerTrampoline();
    int popCatch = ctx.catchPopFrame();

    // Non-tail: push the real continuation frame first (results come from IO registers).
    ctx.pushReturnFrameIfNeeded(k, m);

    CodeBuilder cb = m.cb;
    // Handler closure under CatchFrame.
    cb.aload(1);
    cb.ldc(0);
    cb.ldc(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserve", MethodTypeDesc.of(CD_boolean, CD_int, CD_int));
    Label ok0 = cb.newLabel();
    cb.ifne(ok0);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok0);
    cb.aload(1);
    cb.aload(handler.local().slot());
    cb.invokevirtual(Codegen.CD_FIBER, "pushR", MethodTypeDesc.of(CD_void, CD_Object));

    // CatchFrame.push(f, trampoline, f.mask)
    cb.aload(1);
    ctx.infoLoad(trampoline).accept(cb);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "mask", CD_int);
    cb.invokestatic(Codegen.CD_CATCH_FRAME, "push",
        MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, Codegen.CD_INFO, CD_int));
    Label ok1 = cb.newLabel();
    cb.ifne(ok1);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok1);

    // pop-catch return point (0 saved slots).
    cb.aload(1);
    cb.ldc(0);
    cb.ldc(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserve", MethodTypeDesc.of(CD_boolean, CD_int, CD_int));
    Label ok2 = cb.newLabel();
    cb.ifne(ok2);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(ok2);
    cb.aload(1);
    ctx.infoLoad(popCatch).accept(cb);
    cb.invokevirtual(Codegen.CD_FIBER, "pushInfo", MethodTypeDesc.of(CD_void, Codegen.CD_INFO));

    ctx.enterNullary(io.local().slot(), m);
  }

  /**
   * {@code maskAsyncExceptions#}/{@code maskUninterruptible#}/{@code unmaskAsyncExceptions#}
   * {@code action s}: push {@link ghcjvm.rts.MaskFrame} with the previous mask, set
   * {@code Fiber.mask}, enter {@code action}. MaskFrame restores on return/unwind.
   */
  private static void emitMask(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx, int newMask)
      throws Codegen.Failure {
    Codegen.Val action = ctx.argVal(op.args().get(0), m);
    if (!action.ref() || action.local() == null) {
      throw new Codegen.Failure(op.op().name() + " expects a reference-lane action local");
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty(op.op().name()), 192);

    ctx.pushReturnFrameIfNeeded(k, m);

    CodeBuilder cb = m.cb;
    // MaskFrame.push(f, f.mask); then assign the new mask.
    cb.aload(1);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "mask", CD_int);
    cb.invokestatic(Codegen.CD_MASK_FRAME, "push",
        MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, CD_int));
    Label okPush = cb.newLabel();
    cb.ifne(okPush);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MethodTypeDesc.of(CD_int));
    cb.ireturn();
    cb.labelBinding(okPush);
    cb.aload(1);
    cb.ldc(newMask);
    cb.putfield(Codegen.CD_FIBER, "mask", CD_int);

    ctx.enterNullary(action.local().slot(), m);
  }
}
