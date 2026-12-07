// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.VarArg;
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
    out.put("retry#", StmFamily::emitRetry);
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
  /**
   * B3 precomputed descriptors: the blocking handlers below used to build
   * these per emission (frame pushes, inline finishes on every
   * atomically#/retry#/catchRetry# site). The call shapes are frozen
   * by the RTS frame signatures, so the constants are shared with zero
   * behavior change. {@code MT_RETRY} is static-only: {@code Stm.retry}
   * takes the fiber as an explicit argument, so {@code (Fiber)I} is
   * correct there; every {@code invokevirtual} on {@code Fiber}
   * ({@code reserveFailed}, {@code stackDepthRefs}) takes {@code ()I}
   * ({@link Codegen#MT_INT}) because the receiver is already consumed.
   */
  private static final MethodTypeDesc MT_RETRY =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER);
  private static final MethodTypeDesc MT_PUSH_ACTION =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, CD_Object);
  private static final MethodTypeDesc MT_PUSH_LAZY2 =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, Codegen.CD_INFO, CD_Object,
          CD_Object, CD_int, CD_int);
  private static final MethodTypeDesc MT_FINISH_INLINE =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_int);
  private static final MethodTypeDesc MT_PUSH_BINARY =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, CD_Object, CD_Object);

  /**
   * B3 cold arity-refusal builder shared by all STM lanes (no per-name
   * duplication). The {@code checked} guard keeps only the length tests
   * plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "stm ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "stm ".concat(op).concat(
            " emitter physical slot arity: saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "stm ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "stm ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter stmOwned = (cb, a, r) -> {
      throw new IllegalStateException("STM control primop must be emitted by Codegen");
    };
    out.put("atomically#", stmOwned);
    out.put("retry#", stmOwned);
    out.put("catchRetry#", stmOwned);

    out.put("newTVar#", checked("newTVar#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.invokestatic(CD_STM, "newTVar", MT_STM_NEW_TVAR);
      cb.astore(r[0]);
    }));

    out.put("readTVar#", checked("readTVar#", 1, 1, (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_TVAR);
      cb.invokestatic(CD_STM, "readTVar", MT_STM_READ_TVAR);
      cb.astore(r[0]);
    }));

    out.put("writeTVar#", checked("writeTVar#", 2, 0, (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_TVAR);
      cb.aload(a[1]);
      cb.invokestatic(CD_STM, "writeTVar", MT_STM_WRITE_TVAR);
    }));

    out.put("readTVarIO#", checked("readTVarIO#", 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_TVAR);
      cb.invokestatic(CD_STM, "readTVarIO", MT_STM_READ_TVAR_IO);
      cb.astore(r[0]);
    }));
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
   * B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
   * {@code ExceptionFamily}): the control-effect set is frozen, so one
   * static instance serves every query instead of a fresh 3-element
   * {@code Set.of} per call.
   */
  private static final Set<String> CONTROL_EFFECTS =
      Set.of("atomically#", "retry#", "catchRetry#");

  @Override
  public Set<String> controlEffects() {
    return CONTROL_EFFECTS;
  }

  /*
   * Note [Lazy atomically action shape]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Slice B admits an {@code atomically#} action to the Pap-free lazy frame
   * when it is a registered local {@code [VOID]} direct closure capturing
   * at most 2 reference lanes and zero word lanes (see {@link
   * #isLazy2AtomicallyAction}). Fail-closed: mask-wrapper actions keep the
   * materialized path (their toggle still inlines around the inner
   * invocation in {@code Codegen#emitInvokeActionVoid}), and any non-local,
   * non-void, or wider shape keeps the exact materialized frame. The pushed
   * lazy frame carries the entry plus the live capture locals, so sharing stays
   * correct (each push snapshots the current captures); the cold legs
   * materialize an equal {@code Pap} per push. The RTS half of the split
   * (frame layout, commit protocol) is documented by the Slice-B Pap-free
   * lazy frame note in {@link ghcjvm.rts.AtomicallyFrame}.
   */

  /**
   * Slice B: true when the {@code atomically#} action has the lazy shape.
   * See Note [Lazy atomically action shape].
   */
  private static boolean isLazy2AtomicallyAction(
      ghcjvm.compiler.Jstg.Arg actionArg, Codegen.Method m) {
    if (!(actionArg instanceof VarArg va)) {
      return false;
    }
    if (m.maskedDirectActions.containsKey(va.id().key())) {
      return false;
    }
    Codegen.LocalDirectClosure ldc = m.localDirectClosures.get(va.id().key());
    if (ldc == null || !ldc.isVoidAction()) {
      return false;
    }
    List<Codegen.Local> frees = ldc.freeLocals();
    if (frees.size() > 2) {
      return false;
    }
    for (Codegen.Local fl : frees) {
      if (fl == null || !fl.ref()) {
        return false;
      }
    }
    return true;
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
   *
   * <p>Slice B: a lazy-shape action (see {@link #isLazy2AtomicallyAction})
   * pushes the Pap-free {@code LAZY2_FRAME} (entry plus captures, no heap
   * {@code Pap}) and completes through {@code finishInlineLazy2} (same
   * commit/reenter/park verdicts, Pap materialized only on the cold legs);
   * after a synchronous commit the direct-return and loop-return gates inline
   * the pushed continuation before the {@code finishInlineReturnFrame}
   * fallback, so worker loops reach their backedge with zero {@code b<ret>}
   * frames and zero {@code Dispatcher} bounces.
   */
  private static void emitAtomically(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    if (op.args().size() != 2) {
      throw new Codegen.Failure("atomically# expects an action and State# arguments");
    }
    Codegen cg = m.codegen();
    // Slice B: resolve the lazy shape before touching argVal (the shape gate
    // needs only the closure registration, never the Pap slot).
    boolean lazy2 = isLazy2AtomicallyAction(op.args().get(0), m);
    Codegen.Val action = null;
    Codegen.LocalDirectClosure lazyLdc = null;
    if (!lazy2) {
      action = ctx.argVal(op.args().get(0), m);
      if (!action.ref() || action.local() == null) {
        throw new Codegen.Failure("atomically# expects a reference-lane action local");
      }
    } else {
      lazyLdc = m.localDirectClosures.get(((VarArg) op.args().get(0)).id().key());
      if (lazyLdc == null || !isLazy2AtomicallyAction(op.args().get(0), m)) {
        throw new Codegen.Failure("atomically# lazy action vanished before push");
      }
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("atomically#", 384);
    // Non-tail: push the real continuation frame first (results come from IO registers).
    Codegen.PushedReturnFrame retFrame = cg.pushReturnFrameForInline(k, m);
    CodeBuilder cb = m.cb;
    if (!lazy2) {
      cb.aload(1);
      cb.aload(action.local().slot());
      cb.invokestatic(Codegen.CD_ATOMICALLY_FRAME, "push", MT_PUSH_ACTION);
    } else {
      // Slice B lazy push: the action entry Info, the captures in free
      // order (missing lanes push null), then freeCount and arityLeft as
      // separate ints matching AtomicallyFrame.pushLazy2 — no heap Pap.
      int freeCount = lazyLdc.freeLocals().size();
      cb.aload(1);
      ctx.infoLoad(lazyLdc.label()).accept(cb);
      if (freeCount > 0) {
        cb.aload(lazyLdc.freeLocals().get(0).slot());
      } else {
        cb.aconst_null();
      }
      if (freeCount > 1) {
        cb.aload(lazyLdc.freeLocals().get(1).slot());
      } else {
        cb.aconst_null();
      }
      cb.ldc(freeCount);
      cb.ldc(lazyLdc.arityLeft());
      cb.invokestatic(Codegen.CD_ATOMICALLY_FRAME, "pushLazy2", MT_PUSH_LAZY2);
    }
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", Codegen.MT_INT);
    cb.ireturn();
    cb.labelBinding(ok);
    // Wave 29E / Wave 33I: record post-push ref depth, then invoke the action
    // directly when it is a registered local [VOID] closure (Pap stays
    // materialized for AtomicallyFrame retry/conflict re-entry) or through
    // applyVoid otherwise. A direct RETURN pops the atomically frame inline
    // (commit, reenter, or park) and either tails or resumes the pushed
    // continuation frame.
    Codegen.Local depthSlot = m.alloc(false);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "stackDepthRefs", Codegen.MT_INT);
    cb.istore(depthSlot.slot());
    int stSlot = cg.emitInvokeActionVoid(op.args().get(0), m);
    cb.iload(stSlot);
    cb.ldc(Abi.RETURN);
    Label nonReturn = cb.newLabel();
    cb.if_icmpne(nonReturn);
    cb.aload(1);
    cb.iload(depthSlot.slot());
    if (!lazy2) {
      cb.invokestatic(Codegen.CD_ATOMICALLY_FRAME, "finishInline", MT_FINISH_INLINE);
    } else {
      cb.invokestatic(Codegen.CD_ATOMICALLY_FRAME, "finishInlineLazy2", MT_FINISH_INLINE);
    }
    Codegen.Local st2 = m.alloc(false);
    cb.istore(st2.slot());
    cb.iload(st2.slot());
    cb.ldc(Integer.MIN_VALUE);
    Label returnSt2 = cb.newLabel();
    cb.if_icmpne(returnSt2);
    if (retFrame == null) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    } else if (cg.tryInlineAtomicallyReturnFrame(retFrame, k, m)) {
      // Slice B: the continuation was inlined above (cold bounce marked) and
      // every inlined path terminates in the continuation transfer (the same
      // contract as emitDirectReturnEpilogue's inline legs). Emit nothing
      // here: a trailing ldc/ireturn would be dead bytes before returnSt2's
      // binding, which the ClassFile builder rewrites with athrow plus a
      // java/lang/Throwable StackMapTable frame that the Loader refuses
      // (see finishInlineReturnFrame's Wave 32C contract). returnSt2 stays
      // live via the if_icmpne jump above; when this leg declines the
      // fallback below takes the bounce path (its immediate leg is subsumed
      // by tryInline's wider direct gate), so its trailer stays live.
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
  private static void emitRetry(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    if (op.args().size() != 1) {
      throw new Codegen.Failure("retry# expects a State# argument");
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("retry#", 32);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.invokestatic(Codegen.CD_STM, "retry", MT_RETRY);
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
    if (op.args().size() != 3) {
      throw new Codegen.Failure("catchRetry# expects left, right, and State# arguments");
    }
    Codegen.Val left = ctx.argVal(op.args().get(0), m);
    Codegen.Val right = ctx.argVal(op.args().get(1), m);
    if (!left.ref() || left.local() == null || !right.ref() || right.local() == null) {
      throw new Codegen.Failure("catchRetry# expects reference-lane left and right locals");
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode("catchRetry#", 384);
    Codegen cg = m.codegen();
    // Non-tail: push the real continuation frame first (results come from IO registers).
    Codegen.PushedReturnFrame retFrame = cg.pushReturnFrameForInline(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(left.local().slot());
    cb.aload(right.local().slot());
    cb.invokestatic(Codegen.CD_CATCH_RETRY_FRAME, "push", MT_PUSH_BINARY);
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", Codegen.MT_INT);
    cb.ireturn();
    cb.labelBinding(ok);
    // Wave 29E / Wave 33I: record post-push ref depth, then invoke left
    // directly when it is a registered local [VOID] closure or through
    // applyVoid otherwise.
    Codegen.Local depthSlot = m.alloc(false);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "stackDepthRefs", Codegen.MT_INT);
    cb.istore(depthSlot.slot());
    int stSlot = cg.emitInvokeActionVoid(op.args().get(0), m);
    cb.iload(stSlot);
    cb.ldc(Abi.RETURN);
    Label nonReturn = cb.newLabel();
    cb.if_icmpne(nonReturn);
    cb.aload(1);
    cb.iload(depthSlot.slot());
    cb.invokestatic(Codegen.CD_CATCH_RETRY_FRAME, "finishInline", MT_FINISH_INLINE);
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
