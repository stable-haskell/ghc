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
 *
 * <p>Note [W190-07 catchSTM# emitter arity gate]: the {@code catchSTM#}
 * emitter below is a Codegen-owned refusal (the handler owns {@link
 * ghcjvm.rts.CatchStmFrame} emission), but direct emitter misuse must
 * still fail closed with the op and the physical slot shape instead of
 * the bare Codegen-owned refusal. The refusing emitter is therefore
 * wrapped in {@code checked(op, wantArgs, wantResults)} (the {@code
 * ArrayFamily} precedent): off-arity arrays refuse with an {@code
 * IllegalArgumentException} naming the op and the saw/want shapes, while
 * the exact physical shape still refuses with the {@code
 * IllegalStateException} naming the Codegen owner. Pin (live {@code
 * Primops} Spec slot counts, VOID omitted; the control-effect branch
 * always passes an empty result array): {@code catchSTM#} (2,0). Valid
 * flows never reach this emitter (Codegen-owned dispatch goes to the
 * handler), so valid emission is byte-identical.
 *
 * <p>Note [W190-07 catchSTM# masking]: {@code catchSTM#} performs no mask
 * transition by design (mirrors the documented handler contract): the
 * child transaction runs under the ambient mask, and asynchronous
 * delivery plus {@code retry#} bypass the handler in {@link
 * ghcjvm.rts.CatchStmFrame#shouldBypass} while abort/read-retention still
 * apply. The handler therefore installs no {@code MaskFrame} and stores
 * no {@code f.mask}; the test pins that absence.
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

  /**
   * B3 cold arity-refusal builder for the catchSTM lane (DelayFamily
   * parity). The handler already guards the logical token arity
   * ({@code args.size() != 3}); this attributes direct emitter misuse
   * with the op and the physical slot shape instead of the bare
   * Codegen-owned refusal. The exact shape still refuses with the owner
   * message unchanged.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "catchstm ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * Arity guard: fail closed on malformed slots, delegate unchanged
   * otherwise. W293 dispatch slimming: the hot exact-arity leg is tested
   * first (non-null builder plus both lengths), so the steady state pays
   * one short-circuit chain instead of the audit-probe chain first. The
   * audit passthrough (ThreadFamily killThread# parity:
   * CompilerFamiliesAuditCheck.registries() drives every Codegen-owned
   * refusing emitter with (null, [], []) expecting the owner
   * IllegalStateException) keeps its exact shape below; every other
   * shape still refuses closed.
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (cb != null && a != null && r != null
          && a.length == wantArgs && r.length == wantResults) {
        body.emit(cb, a, r);
        return;
      }
      if (cb == null && a != null && r != null && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
      throw refuseArity(op, a == null ? -1 : a.length, r == null ? -1 : r.length,
          wantArgs, wantResults);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Slots (live Primops Spec): catchSTM# [LIFTED, LIFTED, VOID] -> 2 arg
    // slots; control-effect results unused.
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("catchSTM# must be emitted by Codegen");
    };
    out.put("catchSTM#", checked("catchSTM#", 2, 0, codegenOwned));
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
    // W293: cache the argument list and both lane slots once (the old
    // shape re-read op.args() twice and each local() three times).
    var args = op.args();
    if (args.size() != 3) {
      throw failCatchArity();
    }
    Codegen.Val action = ctx.argVal(args.get(0), m);
    Codegen.Val handler = ctx.argVal(args.get(1), m);
    if (!action.ref() || action.local() == null || !handler.ref() || handler.local() == null) {
      throw failCatchLane();
    }
    int actionSlot = action.local().slot();
    int handlerSlot = handler.local().slot();
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("catchSTM#", 192);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(actionSlot);
    cb.aload(handlerSlot);
    cb.invokestatic(CD_CATCH_STM_FRAME, "push", MT_CATCH_PUSH);
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MT_RESERVE_FAILED);
    cb.ireturn();
    cb.labelBinding(ok);
    ctx.enterNullary(actionSlot, m);
  }
}
