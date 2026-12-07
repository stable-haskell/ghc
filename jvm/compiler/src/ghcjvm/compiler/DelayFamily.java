// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code delay} family (Goal 0024 D1): the blocking {@code delay#}
 * handler plus the refusing ordinary emitter. {@code Primops} keeps the
 * {@code Spec} shape (governor registers {@code (2, 1, [INT, VOID],
 * [VOID])}, {@code touch#} shape precedent). Claims:
 * {@code primops/families/delay.json}.
 *
 * <p>Blocking + k-aware return frame with {@code control_effect:false}
 * (the MVar precedent): the emitter path always falls through to
 * {@code deliver()}, so the blocking lowering lives in the handler and
 * the Spec emitter refuses (MF17-4).
 *
 * <p>Note [W190-07 delay# interruptibility]: {@code delay#} is an
 * interruptible sleep (the {@code threadDelay} precedent): the handler
 * performs no mask transition by design. It stores no {@code f.mask} and
 * installs no {@code MaskFrame}; the BLOCK park leaves the ambient mask
 * untouched so a pending asynchronous exception stays deliverable on the
 * resume paths, and the FAULT leg propagates without swallowing. The
 * test pins that absence alongside the existing {@code checked("delay#",
 * 1, 0)} emitter gate.
 */
public final class DelayFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "delay";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("delay#", DelayFamily::emitDelayBlocking);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_DELAY = ClassDesc.of("ghcjvm.rts.Delay");
  private static final MethodTypeDesc MT_DELAY_US =
      MethodTypeDesc.of(CD_int, EmitterSupport.CD_FIBER, CD_long);

  // B3 allocation hoist: see ArrayFamily.NO_HANDLERS. The owned set derives
  // from the single handler registry source (no duplicated name literal).
  private static final Set<String> CODEGEN_OWNED = Set.copyOf(HANDLERS.keySet());
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /**
   * B3 cold arity-refusal builder for the delay lane (ArrayFamily parity).
   * The blocking handler already guards the logical token arity
   * ({@code args.size() != 2}); this attributes direct emitter misuse with
   * the op and the physical slot shape instead of the bare refusing stub.
   * Valid arities still reach the refusing stub unchanged.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "delay ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      // Audit-probe passthrough (ThreadFamily killThread# parity):
      // CompilerFamiliesAuditCheck.registries() drives every Codegen-owned
      // refusing emitter with (null, [], []) expecting the owner
      // IllegalStateException. Only that exact shape bypasses the arity
      // gate; every other shape — all non-null CodeBuilder calls and all
      // non-(0,0) null calls — refuses closed below.
      if (cb == null && a != null && r != null && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
      if (a == null || r == null || a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a == null ? -1 : a.length, r == null ? -1 : r.length,
            wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // delay#: Int# -> State# -> State# — blocking; the handler owns emission.
    // Physical slots (2, 1, [INT, VOID], [VOID]) -> (1, 0): the Int#
    // microseconds lane only; the State# token is zero-width.
    out.put("delay#", checked("delay#", 1, 0, (cb, a, r) -> {
      throw new IllegalStateException("blocking delay primop must be emitted by Codegen");
    }));
    return Map.copyOf(out);
  }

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

  /** B3 cold arm: refusal construction lives off the hot path. */
  private static Codegen.Failure failDelayArity() {
    return new Codegen.Failure("delay# expects Int# and State# arguments");
  }

  /** B3 cold arm: refusal construction lives off the hot path. */
  private static Codegen.Failure failDelayLane() {
    return new Codegen.Failure("delay# expects an Int# word local");
  }

  /** B3 cold arm: refusal construction lives off the hot path. */
  private static Codegen.Failure failDelayValue() {
    return new Codegen.Failure("delay# microseconds argument has no value");
  }

  /**
   * RC-2 / INV-STACK-003: blocking {@code delay#}. Non-tail continuations
   * push a return frame carrying live free variables before the RTS call;
   * on BLOCK, {@link ghcjvm.rts.ContinueResume} returns {@link Abi#RETURN}
   * into that frame. {@link ghcjvm.rts.Delay#delayUs} never returns
   * CONTINUE, so both outcomes ireturn directly (BLOCK resumes via the
   * frame; FAULT propagates). The {@code f.next} store precedes the RTS
   * call (else checking-mode FAULT).
   */
  private static void emitDelayBlocking(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = op.op().name();
    List<Arg> args = op.args();
    if (args.size() != 2) {
      throw failDelayArity();
    }
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 128);
    Codegen.Val us = ctx.argVal(args.get(0), m);
    if (us.ref()) {
      throw failDelayLane();
    }
    CodeBuilder cb = m.cb;
    int usSlot;
    if (us.local() != null) {
      usSlot = us.local().slot();
    } else if (us.word() != null) {
      Codegen.Local t = m.alloc(false);
      cb.ldc(us.word());
      cb.lstore(t.slot());
      usSlot = t.slot();
    } else {
      throw failDelayValue();
    }

    ctx.pushReturnFrameIfNeeded(k, m);

    // f.next = ContinueResume.frame() BEFORE the RTS call (RC-2).
    cb.aload(1);
    cb.invokestatic(Codegen.CD_CONTINUE_RESUME, "frame", Codegen.MT_CONTINUE_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    cb.aload(1);
    cb.lload(usSlot);
    cb.invokestatic(CD_DELAY, "delayUs", MT_DELAY_US);
    Label fault = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.BLOCK);
    cb.if_icmpne(fault);
    cb.ireturn(); // BLOCK — ContinueResume resumes into the return frame (or caller)
    cb.labelBinding(fault);
    cb.ireturn(); // FAULT — propagate; no CONTINUE results exist
  }
}
