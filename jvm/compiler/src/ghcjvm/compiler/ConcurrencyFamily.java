// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code concurrency} family (Goal 0024 T0): the {@code yield#}
 * handler plus the refusing ordinary emitter. {@code Primops} keeps the
 * {@code Spec} shape (governor registers {@code (1, 1, [VOID],
 * [VOID])}). Claims: {@code primops/families/concurrency.json}.
 *
 * <p>Blocking + k-aware return frame with {@code control_effect:false}
 * (the delay/MVar precedent): the emitter path always falls through to
 * {@code deliver()}, so the blocking lowering lives in the handler and
 * the Spec emitter refuses (MF17-4). {@code yield#} never parks (no
 * BLOCK arm): it returns {@link Abi#YIELD}, which the existing
 * scheduler arm re-readies, so the claim sets {@code parks:false}.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared lowering per shape, cold builders
 * via {@code .concat(...)}.
 */
public final class ConcurrencyFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "concurrency";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("yield#", ConcurrencyFamily::emitYieldBlocking);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // yield#: State# -> State# — blocking; the handler owns emission.
    out.put("yield#", (cb, a, r) -> {
      throw new IllegalStateException("blocking yield primop must be emitted by Codegen");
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

  /*
   * Note [B3 misc codegen control effects]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `yield#` never parks (see `emitYieldBlocking`), so this family declares
   * no control effects. The empty set is a shared static: `controlEffects()`
   * is consulted per primop during admission, and a per-call `Set.of()`
   * would allocate one immutable set per query for an answer that never
   * changes. Identity is pinned by `PerfCodegenMiscB3Check`
   * (`regression-controlfx-shared` asserts the same instance across calls).
   */
  private static final Set<String> NO_CONTROL_FX = Set.of();

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_FX;
  }

  /**
   * RC-2 / INV-STACK-003: cooperative {@code yield#}. Non-tail
   * continuations push a return frame carrying live free variables
   * before the yield; on re-dispatch {@link ghcjvm.rts.ContinueResume}
   * returns {@link Abi#RETURN} into that frame. The {@code f.next}
   * store precedes the {@link Abi#YIELD} return (else checking-mode
   * FAULT on resume). YIELD carries no values: registers and the
   * explicit stack already hold them. No RTS call is needed and no
   * fuel is consumed here (explicit yield, not the fuel backedge;
   * the dispatcher resets fuel on the YIELD arm).
   *
   * <p>B3 outlined refusal: both arity and lane refusals in the handler
   * below share this one cold throw site with a single message.
   */
  // B3 outlined refusal (see Note [B3 Compiler Tail Fams Perf] on
  // ArrayFamily): message construction lives off the hot path; the
  // literal needs no concatenation at all.
  private static Codegen.Failure failYield() {
    return new Codegen.Failure("yield# expects a State# argument");
  }

  private static void emitYieldBlocking(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = op.op().name();
    List<Arg> args = op.args();
    if (args.size() != 1) {
      throw failYield();
    }
    Arg state = args.get(0);
    if (!(state instanceof VarArg va) || m.locals.containsKey(va.id().key())) {
      // The State# token is zero-width: it has no local slot. A literal
      // or a slotted (INT/ref-lane) variable is a malformed call site.
      throw failYield();
    }
    // B3 misc: the deferred budget check keeps the exact refusal while the
    // hot path skips the eagerly rendered owner string (see Note [B3
    // misc-b3 deferred owner pretty] on CodegenCtx).
    ctx.requireMethodCode(name, 128);

    ctx.pushReturnFrameIfNeeded(k, m);

    // f.next = ContinueResume.frame() BEFORE the YIELD return (RC-2).
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.invokestatic(Codegen.CD_CONTINUE_RESUME, "frame", Codegen.MT_CONTINUE_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
    cb.ldc(Abi.YIELD);
    cb.ireturn();
  }
}
