// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Codegen-owned keepAlive# lowering; Admission owns the full formal shape.
 *
 * <p>B3 prim-misc slice: the descriptor stays {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); the refusing emitter keeps its exact {@code
 * IllegalStateException} contract (Codegen-owned dispatch cannot live in
 * a plain emitter).
 */
public final class KeepAliveFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_KEEP_ALIVE = ClassDesc.of("ghcjvm.rts.KeepAlive");
  private static final MethodTypeDesc MT_APPLY =
      MethodTypeDesc.of(CD_int, EmitterSupport.CD_FIBER, CD_Object, CD_Object);
  private static final Map<String, Handler> HANDLERS =
      Map.of("keepAlive#", KeepAliveFamily::emitKeepAlive);
  private static final Map<String, Primops.Emitter> EMITTERS = Map.of("keepAlive#",
      (cb, a, r) -> {
        throw new IllegalStateException("keepAlive# must be emitted by Codegen");
      });

  // B3 prim-misc static registries: the S3 gates query these per
  // instantiation, so fresh per-call sets would allocate with zero
  // information.
  private static final Set<String> CONTROL_EFFECTS = Set.of("keepAlive#");
  private static final Set<String> CODEGEN_OWNED = HANDLERS.keySet();

  @Override
  public String id() {
    return "keepalive";
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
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
    return CONTROL_EFFECTS;
  }

  /*
   * Note [W194-05 KeepAlive Handler Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The handler below resolves JVM locals for its operands, so a null
   * carrier (op, continuation, method, or context) used to surface as
   * the JVM's own NullPointerException with no op attribution, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * was silently emitted into the classfile far from the offending
   * primop site. The entry therefore pins the carrier first (a null
   * carrier refuses with the attributed shape text), then the exact
   * arity, then the kept/action lane check, then the u2 slot bounds,
   * and only then the zero-width State# pin. The kept/action lane
   * check stays before the State# pin so exact-arity all-word probes
   * keep reporting their lane witness first
   * (CompilerFamiliesAuditCheck pass-through legs). The RTS
   * KeepAlive.apply call is the keep-alive sequence point (the helper
   * runs the action first and the reachability fence after, in program
   * order); the return-frame push precedes the call and the call
   * dominates the token return, so no reordering can strand the kept
   * object past the action.
   */

  /** B3 cold arm: shape refusal construction lives off the hot path. */
  private static Codegen.Failure failKeepAliveArity() {
    return new Codegen.Failure("keepAlive# expects three arguments and one lifted result");
  }

  /** B3 cold arm: State# refusal construction lives off the hot path. */
  private static Codegen.Failure failKeepAliveState() {
    return new Codegen.Failure("keepAlive# expects a zero-width State# argument");
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /** B3 cold arm: slot-bound refusal construction lives off the hot path. */
  private static Codegen.Failure failKeepAliveSlot(String lane, int slot) {
    return new Codegen.Failure("keepAlive# slot index out of bounds: " + lane
        + " saw " + slot + ", want [0, 65535]");
  }

  /**
   * Zero-width {@code State#} pin at logical position 1 (the
   * ContinuationFamily/PromptTagFamily precedent): the position is erased,
   * so only the absence of a runtime local proves it. A live word or
   * reference value threaded into the position previously sailed past
   * every Codegen gate (the kept/action lane checks never resolve it), so
   * the reachability barrier emitted as if well-formed; now it refuses
   * fail-closed. Runs after the lane gates so a word-lane kept still
   * reports its lane witness first.
   */
  private static void requireState(OpE op, Codegen.Method m) throws Codegen.Failure {
    Arg s = op.args().get(1);
    if (!(s instanceof VarArg va) || m.locals.containsKey(va.id().key())
        || (va.id().isLocal() && !m.zeroWidth.contains(va.id().key()))) {
      throw failKeepAliveState();
    }
  }

  private static void emitKeepAlive(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    if (op == null || k == null || m == null || ctx == null
        || op.args() == null || op.resultReps() == null) {
      throw failKeepAliveArity();
    }
    if (op.args().size() != 3 || !op.resultReps().equals(List.of(Rep.LIFTED))) {
      throw failKeepAliveArity();
    }
    // State# is a formal zero-width argument. It must never become a JVM value.
    // Exact kept/action/State# representations are checked by Admission.
    Codegen.Val kept = ctx.argVal(op.args().get(0), m);
    Codegen.Val action = ctx.argVal(op.args().get(2), m);
    if (!kept.ref() || kept.local() == null || !action.ref() || action.local() == null) {
      throw new Codegen.Failure("keepAlive# expects reference-lane kept and action locals");
    }
    int keptSlot = kept.local().slot();
    int actionSlot = action.local().slot();
    if (keptSlot < 0 || keptSlot > MAX_LOCAL) {
      throw failKeepAliveSlot("kept", keptSlot);
    }
    if (actionSlot < 0 || actionSlot > MAX_LOCAL) {
      throw failKeepAliveSlot("action", actionSlot);
    }
    requireState(op, m);
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("keepAlive#", 256);
    ctx.pushReturnFrameIfNeeded(k, m);
    m.cb.aload(1);
    m.cb.aload(keptSlot);
    m.cb.aload(actionSlot);
    m.cb.invokestatic(CD_KEEP_ALIVE, "apply", MT_APPLY);
    m.cb.ireturn();
  }
}
