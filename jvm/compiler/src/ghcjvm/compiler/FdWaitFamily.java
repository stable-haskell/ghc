// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * waitRead#/waitWrite# (Goal 0024 fd-wait row): blocking fd
 * readiness over the row-specific {@code FdWaitOps} service.
 *
 * <p>Shape mirrors {@code delay#}: handlers own emission
 * (codegenOwned, parks), ordinary emitters refuse. The RTS call
 * returns {@code Abi.BLOCK} (parked, resume via ContinueResume),
 * {@code Abi.CONTINUE} (observed ready inline, fall through to the
 * VOID deliver), or propagates {@code Abi.RAISE}/{@code Abi.FAULT}
 * (bad-fd raise, loud resource/config failure).
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Set.of}); the
 * refusing emitters keep their exact {@code IllegalStateException}
 * contract (blocking waits must be emitted by Codegen).
 */
public final class FdWaitFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "wait";
  }

  private static final MethodTypeDesc MT_WAIT =
      MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;J)I");

  private static final MethodTypeDesc MT_CLEAR_BANK = MethodTypeDesc.ofDescriptor("()V");

  private static final ClassDesc CD_FDWAITOPS = ClassDesc.of("ghcjvm.rts.FdWaitOps");

  private static final Map<String, Handler> HANDLERS =
      Map.of("waitRead#", FdWaitFamily::emitWaitBlocking,
          "waitWrite#", FdWaitFamily::emitWaitBlocking);

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  // B3 prim-misc static registries: the S3 gates query these per
  // instantiation, so fresh per-call sets would allocate with zero
  // information.
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();
  private static final Set<String> CODEGEN_OWNED = HANDLERS.keySet();

  private static final Map<String, Primops.Emitter> EMITTERS = Map.of(
      // waitRead#/waitWrite#: Int# -> State# -> State# — blocking; the handler owns emission.
      "waitRead#", (cb, a, r) -> {
        throw new IllegalStateException("blocking wait primop must be emitted by Codegen");
      },
      "waitWrite#", (cb, a, r) -> {
        throw new IllegalStateException("blocking wait primop must be emitted by Codegen");
      });

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  /**
   * RC-2 / INV-STACK-003: blocking fd wait (killThread# shape: VOID
   * + BLOCK + RAISE + CONTINUE). Non-tail continuations push a
   * return frame carrying live free variables before the RTS call;
   * on BLOCK, {@link ghcjvm.rts.ContinueResume} returns
   * {@link Abi#RETURN} into that frame. CONTINUE normalizes the
   * VOID extent again and returns through the pushed frame
   * (non-tail) or delivers directly (tail); pushing then entering
   * ToBlock/Scrut directly would corrupt the stack. RAISE/FAULT
   * propagate. Result banks are cleared before the handshake and
   * before continuing (stale-reference extent invariant).
   */
  private static void emitWaitBlocking(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = op.op().name();
    List<Arg> args = op.args();
    if (args.size() != 2) {
      throw new Codegen.Failure(name + " expects Int# and State# arguments");
    }
    String method;
    if ("waitRead#".equals(name)) {
      method = "waitRead";
    } else if ("waitWrite#".equals(name)) {
      method = "waitWrite";
    } else {
      throw new Codegen.Failure("foreign operation " + name + " reached code generation");
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 128);
    Codegen.Val fd = ctx.argVal(args.get(0), m);
    if (fd.ref()) {
      throw new Codegen.Failure(name + " expects an Int# word local");
    }
    CodeBuilder cb = m.cb;
    int fdSlot;
    if (fd.local() != null) {
      fdSlot = fd.local().slot();
    } else if (fd.word() != null) {
      Codegen.Local t = m.alloc(false);
      cb.ldc(fd.word());
      cb.lstore(t.slot());
      fdSlot = t.slot();
    } else {
      throw new Codegen.Failure(name + " fd argument has no value");
    }

    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);

    // Normalize the VOID result extent: live values are already
    // preserved in the return frame above (killThread precedent).
    clearResultBank(cb);
    // f.next = ContinueResume.frame() BEFORE the RTS call (RC-2).
    cb.aload(1);
    cb.invokestatic(Codegen.CD_CONTINUE_RESUME, "frame", Codegen.MT_CONTINUE_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    cb.aload(1);
    cb.lload(fdSlot);
    cb.invokestatic(CD_FDWAITOPS, method, MT_WAIT);
    Label cont = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(cont);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(cont);
    Label raised = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.RAISE);
    cb.if_icmpne(raised);
    cb.ireturn(); // RAISE — unwind now; the raise is already armed
    cb.labelBinding(raised);
    Label ready = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(ready);
    cb.ireturn(); // FAULT — propagate; never deliver
    cb.labelBinding(ready);
    cb.pop(); // CONTINUE code
    // Re-normalize before returning into the VOID continuation.
    clearResultBank(cb);

    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }

    // Tail: wait results are all VOID (no lanes); deliver nothing.
    ctx.deliver(List.of(), k, m);
  }

  /** Null every reference register: the VOID-result extent invariant. */
  private static void clearResultBank(CodeBuilder cb) {
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "clearResultBank", MT_CLEAR_BANK);
  }
}
