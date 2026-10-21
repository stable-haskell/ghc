// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code mvar} family (SPEC-GEN S2b, R2): the blocking
 * {@code takeMVar#}/{@code readMVar#}/{@code putMVar#} handler (moved from
 * {@code Codegen.emitMVarBlocking}, {@code k instanceof Tail} split kept)
 * plus the non-blocking emitters (moved from {@code Primops}).
 * {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/mvar.json}.
 */
public final class MVarFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "mvar";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    Handler blocking = MVarFamily::emitMVarBlocking;
    out.put("takeMVar#", blocking);
    out.put("readMVar#", blocking);
    out.put("putMVar#", blocking);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OBJECT_ARR = CD_Object.arrayType();
  private static final ClassDesc CD_MVAR = ClassDesc.of("ghcjvm.rts.MVar");
  private static final ClassDesc CD_PUT_RESUME = ClassDesc.of("ghcjvm.rts.MVarPutResume");
  private static final MethodTypeDesc MT_MVAR_INIT = MethodTypeDesc.of(CD_void);
  private static final MethodTypeDesc MT_MVAR_FIBER_I =
      MethodTypeDesc.of(CD_int, EmitterSupport.CD_FIBER);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // newMVar#: State# → (# State#, MVar# #) — creates EMPTY
    out.put("newMVar#", (cb, a, r) -> {
      cb.new_(CD_MVAR);
      cb.dup();
      cb.invokespecial(CD_MVAR, "<init>", MT_MVAR_INIT);
      cb.astore(r[0]);
    });

    Primops.Emitter mvarBlockingOwned = (cb, a, r) -> {
      throw new IllegalStateException("blocking MVar primop must be emitted by Codegen");
    };

    // takeMVar#: MVar# → State# → (# State#, a #)
    out.put("takeMVar#", mvarBlockingOwned);

    // putMVar#: MVar# → a → State# → State#
    out.put("putMVar#", mvarBlockingOwned);

    // readMVar#: MVar# → State# → (# State#, a #)
    out.put("readMVar#", mvarBlockingOwned);

    // tryTakeMVar#: MVar# → State# → (# State#, Int#, a #)
    out.put("tryTakeMVar#", (cb, a, r) -> {
      emitMVarTry(cb, a[0], "tryTake", r[0], r[1], /*hasValue*/ true);
    });

    // tryPutMVar#: MVar# → a → State# → (# State#, Int# #)
    out.put("tryPutMVar#", (cb, a, r) -> {
      cb.aload(1);
      cb.invokevirtual(EmitterSupport.CD_FIBER, "clearResultBank", MethodTypeDesc.of(CD_void));
      // value → f.r[1]
      cb.aload(1);
      cb.getfield(EmitterSupport.CD_FIBER, "r", CD_OBJECT_ARR);
      cb.iconst_1();
      cb.aload(a[1]);
      cb.aastore();
      cb.aload(a[0]);
      cb.checkcast(CD_MVAR);
      cb.aload(1);
      cb.invokevirtual(CD_MVAR, "tryPut", MT_MVAR_FIBER_I);
      cb.pop(); // CONTINUE
      cb.aload(1);
      cb.getfield(EmitterSupport.CD_FIBER, "w", CD_long.arrayType());
      cb.iconst_0();
      cb.laload();
      cb.lstore(r[0]);
    });

    // tryReadMVar#: MVar# → State# → (# State#, Int#, a #)  (MR-9)
    out.put("tryReadMVar#", (cb, a, r) -> {
      emitMVarTry(cb, a[0], "tryRead", r[0], r[1], true);
    });

    // isEmptyMVar#: MVar# → State# → (# State#, Int# #) — 1# empty, 0# full
    out.put("isEmptyMVar#", (cb, a, r) -> {
      Label empty = cb.newLabel();
      Label done = cb.newLabel();
      cb.aload(a[0]);
      cb.checkcast(CD_MVAR);
      cb.invokevirtual(CD_MVAR, "isEmpty", MethodTypeDesc.ofDescriptor("()Z"));
      cb.ifne(empty);
      cb.lconst_0();
      cb.goto_(done);
      cb.labelBinding(empty);
      cb.lconst_1();
      cb.labelBinding(done);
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
    return Set.of();
  }

  private static void emitMVarTry(
      CodeBuilder cb, int mvarSlot, String method, int flagSlot, int valueSlot, boolean hasValue) {
    cb.aload(mvarSlot);
    cb.checkcast(CD_MVAR);
    cb.aload(1);
    cb.invokevirtual(CD_MVAR, method, MT_MVAR_FIBER_I);
    cb.pop();
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    cb.laload();
    cb.lstore(flagSlot);
    if (hasValue) {
      cb.aload(1);
      cb.getfield(EmitterSupport.CD_FIBER, "r", CD_OBJECT_ARR);
      cb.iconst_0();
      cb.aaload();
      cb.astore(valueSlot);
    }
  }

  /**
   * MV17-1 / RC-2 / INV-STACK-003: blocking {@code takeMVar#}/{@code readMVar#}/
   * {@code putMVar#}. Non-tail continuations push a return frame carrying live
   * free variables before the RTS call. Put uses an explicit pending MVar/value
   * resume; take/read use {@link ghcjvm.rts.ContinueResume}. On CONTINUE without parking,
   * return through the same frame (or deliver to {@link Codegen.Tail}).
   */
  private static void emitMVarBlocking(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = op.op().name();
    Primops.Spec spec = Primops.spec(name);
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);

    boolean isPut = "putMVar#".equals(name);
    boolean hasValue = !"putMVar#".equals(name); // take/read deliver r[0]
    Codegen.Val mvar = ctx.argVal(args.get(0), m);
    if (!mvar.ref() || mvar.local() == null) {
      throw new Codegen.Failure(name + " expects an MVar# reference local");
    }
    Codegen.Val putArg = null;
    if (isPut) {
      putArg = ctx.argVal(args.get(1), m);
      if (!putArg.ref() || putArg.local() == null) {
        throw new Codegen.Failure("putMVar# expects a lifted value local");
      }
    }

    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);

    CodeBuilder cb = m.cb;
    // The caller's live state is now explicit, before the staging bank resets.
    if (isPut) {
      cb.aload(1);
      cb.invokevirtual(Codegen.CD_FIBER, "clearResultBank", MethodTypeDesc.of(CD_void));
    }
    cb.aload(1);
    cb.invokestatic(isPut ? CD_PUT_RESUME : Codegen.CD_CONTINUE_RESUME,
        "frame", Codegen.MT_CONTINUE_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    if (isPut) {
      cb.aload(1);
      cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
      cb.iconst_0();
      cb.aload(mvar.local().slot());
      cb.aastore();
      cb.aload(1);
      cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
      cb.iconst_1();
      cb.aload(putArg.local().slot());
      cb.aastore();
    }
    cb.aload(mvar.local().slot());
    cb.checkcast(Codegen.CD_MVAR);
    cb.aload(1);
    String method = isPut ? "put" : ("readMVar#".equals(name) ? "read" : "take");
    cb.invokevirtual(Codegen.CD_MVAR, method, Codegen.MT_MVAR_FIBER_I);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(cont);
    cb.pop(); // CONTINUE

    if (nonTail) {
      // Results already in fiber registers (r[0] for take/read). Enter return frame.
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }

    // Tail: deliver into caller registers.
    List<Codegen.Val> results = new ArrayList<>();
    for (int i = 0; i < spec.results(); i++) {
      if (spec.resultReps().get(i).isVoid()) {
        continue;
      }
      boolean ref = spec.resultIsRef(i);
      Codegen.Local r = m.alloc(ref);
      if (hasValue && ref) {
        cb.aload(1);
        cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
        cb.iconst_0();
        cb.aaload();
        cb.astore(r.slot());
      }
      results.add(new Codegen.Val(r, null));
    }
    ctx.deliver(results, k, m);
  }
}
