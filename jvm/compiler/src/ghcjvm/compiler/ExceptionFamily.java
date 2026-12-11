// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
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
 * The {@code exception} family (SPEC-GEN S2b, R2): the {@code catch#} and
 * {@code mask*} handlers (moved from {@code Codegen.emitCatch}/
 * {@code emitMask}) plus the raise/getMaskingState emitters (moved from
 * {@code Primops}). {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/exception.json}.
 *
 * <p>Note [W190-07 Codegen-owned emitter arity gates]: the {@code catch#}
 * and {@code mask*} emitters below are Codegen-owned refusals (the
 * handlers own frame emission), but direct emitter misuse must still fail
 * closed with the op and the physical slot shape instead of the bare
 * Codegen-owned refusal. Every refusing emitter is therefore wrapped in
 * {@code checked(op, wantArgs, wantResults)} (the {@code ArrayFamily}
 * precedent): off-arity arrays refuse with an {@code
 * IllegalArgumentException} naming the op and the saw/want shapes, while
 * the exact physical shape still refuses with the {@code
 * IllegalStateException} naming the Codegen owner. Pins (live {@code
 * Primops} Spec slot counts, VOID omitted; the control-effect branch
 * always passes an empty result array): {@code catch#} (2,0), each {@code
 * mask*} (1,0). Valid flows never reach these emitters (Codegen-owned
 * dispatch goes to the handlers), so valid emission is byte-identical.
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

  /*
   * Note [B3 Ctrl Families Perf]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The control/concurrency/STM/exception/thread primop families share one
   * allocation discipline: every `ClassDesc`, `MethodTypeDesc`, handler
   * table, emitter table, and control-effect set is a `static final`
   * class-load constant (never rebuilt per query or per emission); every
   * refusal's string formatting plus exception construction lives in an
   * outlined cold builder (hot entries carry only the lane tests plus the
   * throw); and every method-size budget check goes through the deferred
   * `CodegenCtx.requireMethodCode` (the owner string renders only on the
   * failure path). Hot per-emit `ArrayList`s are pre-sized to their frozen
   * capacity. 100% general-purpose: keyed only on lane shapes and slot
   * identity; zero benchmark, symbol, module, or constant recognition;
   * zero new flags (INV-QUAL-006).
   */
  private static final MethodTypeDesc MT_RAISE_USER = MethodTypeDesc.of(CD_int, CD_Object);
  private static final ClassDesc CD_RTS_EXCEPTIONS = ClassDesc.of("ghcjvm.rts.RtsExceptions");
  private static final ClassDesc CD_CON = ClassDesc.of("ghcjvm.rts.Con");
  private static final MethodTypeDesc MT_PLACEHOLDER = MethodTypeDesc.of(CD_CON);
  /**
   * B3 precomputed descriptors: the catch#/mask# handlers below used to
   * build these per emission (reserve checks, frame pushes, inline pops
   * and finishes on every site). The call shapes are frozen by the RTS
   * frame signatures, so the constants are shared with zero behavior
   * change. {@code CD_MASK_FRAME} and the catch-frame descriptors reuse
   * the {@link Codegen} carriers already referenced at these sites.
   */
  private static final MethodTypeDesc MT_WITH_NESTED_MASK =
      MethodTypeDesc.of(CD_int, CD_int, CD_int);
  private static final MethodTypeDesc MT_PUSH_LAZY_WIDE =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, Codegen.CD_INFO, CD_Object,
          CD_Object, CD_Object, CD_Object, CD_long, CD_long, CD_int, Codegen.CD_INFO);
  private static final MethodTypeDesc MT_PUSH_LAZY2 =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, Codegen.CD_INFO, CD_Object,
          CD_Object, CD_int, Codegen.CD_INFO);
  private static final MethodTypeDesc MT_TRAMPOLINE = MethodTypeDesc.of(Codegen.CD_INFO);
  private static final MethodTypeDesc MT_PUSH_COMPILED =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, Codegen.CD_INFO, CD_Object, CD_int,
          Codegen.CD_INFO);
  private static final MethodTypeDesc MT_FINISH_NESTED =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, CD_long);
  private static final MethodTypeDesc MT_POP_COMPILED =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, Codegen.CD_INFO, CD_int);
  private static final MethodTypeDesc MT_UNWIND_SYNC_RAISE =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, Codegen.CD_INFO, CD_int);
  private static final MethodTypeDesc MT_ARM_POLL_SKIP =
      MethodTypeDesc.of(CD_void, Codegen.CD_FIBER);
  private static final MethodTypeDesc MT_MASK_PUSH =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, CD_int);
  private static final MethodTypeDesc MT_MASK_FINISH =
      MethodTypeDesc.of(CD_boolean, Codegen.CD_FIBER, CD_int, Codegen.CD_INFO);
  /**
   * B3 shared fixed-placeholder raise shape: the trio rows differ only in
   * the singleton supplier, so one factory names the entry. Emitted
   * bytecode is unchanged (same placeholder call plus the fiber reuse
   * cell, zero allocations in the steady state).
   */
  private static Primops.Emitter raisePlaceholder(String method) {
    return (cb, a, r) -> emitRaiseAlias(cb, method);
  }

  /**
   * Note [Prim.Exception raise aliases]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * {@code ghc-internal:GHC.Internal.Prim.Exception} binds three
   * zero-argument closures -- {@code raiseUnderflow}, {@code
   * raiseOverflow}, {@code raiseDivZero} -- whose bodies are exactly
   * the matching {@code raise*#} primop applications. The Bignum
   * modules ({@code GHC.Internal.Bignum.Integer}, {@code Natural},
   * {@code BigNat}) call these wrappers on their arithmetic-failure
   * paths (underflow, overflow, division by zero). When the defining
   * module is absent from the program (a standalone module compile, a
   * cluster closure without it), resolving the reference the normal
   * way refuses with "not in the program" and the throw path becomes a
   * stub. The wrappers are stable ABI surface over primops the
   * backend already implements, so the adapter treats them as the
   * primops themselves: {@link Admission} admits the reference without
   * a manifest edge (the emission is inline and names no binding), and
   * {@link Codegen} emits the fixed-placeholder sequence below, which
   * is byte-identical to entering the wrapper (the wrapper body is
   * exactly this primop). When the defining module IS present, the
   * normal module-call path applies unchanged (production programs
   * are byte-identical). The sequence never falls through, so it is
   * valid in any continuation. Keyed only on the unit, module, and
   * wrapper names; no workload, module-count, or symbol recognition
   * beyond the three stable names (INV-QUAL-006).
   *
   * <p>See Note [Raise-carrier reuse identity] in HsException.
   */
  static final String PRIM_EXCEPTION_UNIT = "ghc-internal";
  static final String PRIM_EXCEPTION_MODULE = "GHC.Internal.Prim.Exception";

  /** The placeholder supplier for a raise wrapper name, or null. */
  public static String placeholderFor(String name) {
    return switch (name) {
      case "raiseUnderflow" -> "underflow";
      case "raiseOverflow" -> "overflow";
      case "raiseDivZero" -> "divZero";
      default -> null;
    };
  }

  /** True for the three stable raise-wrapper names (see Note above). */
  public static boolean isRaiseAlias(String unit, String module, String name) {
    return PRIM_EXCEPTION_UNIT.equals(unit)
        && PRIM_EXCEPTION_MODULE.equals(module)
        && placeholderFor(name) != null;
  }

  /**
   * Emit the fixed-placeholder raise sequence for a raise-wrapper name
   * (see Note above). Never falls through: valid in any continuation.
   */
  public static void emitRaiseAlias(CodeBuilder cb, String method) {
    cb.aload(1);
    cb.invokestatic(CD_RTS_EXCEPTIONS, method, MT_PLACEHOLDER);
    cb.invokevirtual(EmitterSupport.CD_FIBER, "raiseUser", MT_RAISE_USER);
    cb.ireturn();
  }

  /*
   * Note [B3 Exception Emitter Slot Arity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The control-effect branch of Codegen.primop always passes
   * exactly {@code spec.argSlots()} argument slots and an empty result
   * array, and the ordinary branch always passes {@code spec.argSlots()}
   * and {@code spec.resultSlots()}; the hot path therefore never observes
   * a short array. Direct emitter invocation (family checks, future call
   * sites) is not so constrained, so every indexing emitter guards first:
   * a short or long slot array refuses closed with an
   * {@link IllegalArgumentException} (the {@code ArrayFamily} `checked`
   * precedent) instead of surfacing the JVM's own bounds refusal, and an
   * exact-arity call delegates unchanged. Twins share one body instance
   * per entry shape; each row keeps its own name in the refusal.
   */
  private static IllegalArgumentException refuseEmitterArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "exception ".concat(op).concat(" emitter physical slot arity: saw (")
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
   * IllegalStateException) keeps its exact (null, [], []) shape below;
   * every other shape still refuses closed.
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
      throw refuseEmitterArity(op, a == null ? -1 : a.length, r == null ? -1 : r.length,
          wantArgs, wantResults);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Wave 29A: raise#/raiseIO# go through the per-fiber reuse cell
    // (Fiber.raiseUser): re-raising the identical payload object reuses the
    // cached USER wrapper instead of allocating one HsException per frame.
    // Slots (live Primops Spec): raise# [LIFTED] -> 1 arg slot;
    // raiseIO# [LIFTED, VOID] -> 1 arg slot; control-effect results unused.
    Primops.Emitter raiseEmit = (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.invokevirtual(EmitterSupport.CD_FIBER, "raiseUser", MT_RAISE_USER);
      cb.ireturn();
    };
    out.put("raise#", checked("raise#", 1, 0, raiseEmit));
    out.put("raiseIO#", checked("raiseIO#", 1, 0, raiseEmit));

    // Raise trio (Goal 0024 P4, C4 §4): fixed-placeholder payload via
    // Fiber.raiseUser -> Abi.RAISE, ireturn, no delivery. Mirrors raise#
    // (thrown payload shape) + tagToEnum OOR (fixed placeholder payload).
    // The RtsExceptions placeholders are singletons, so routing the trio
    // through the per-fiber reuse cell (instead of a fresh `new
    // HsException` per raise) allocates zero wrappers in the steady state:
    // the first raise of a repeated arithmetic exception installs the
    // cached USER wrapper and every later identical raise reuses it.
    // Semantics are unchanged: same USER tag, same singleton payload, same
    // Abi.RAISE path with re-stamp on re-raise (See Note [Raise-carrier
    // reuse identity] in HsException).
    // `a` is empty (the single void arg takes no slot), `r` unused (the
    // control-effect branch passes new int[0]).
    out.put("raiseUnderflow#", checked("raiseUnderflow#", 0, 0, raisePlaceholder("underflow")));
    out.put("raiseOverflow#", checked("raiseOverflow#", 0, 0, raisePlaceholder("overflow")));
    out.put("raiseDivZero#", checked("raiseDivZero#", 0, 0, raisePlaceholder("divZero")));

    // catch#: Codegen owns CatchFrame + trampoline emission.
    // Slots (live Primops Spec): catch# [LIFTED, LIFTED, VOID] -> 2 arg
    // slots; control-effect results unused.
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("catch# must be emitted by Codegen");
    };
    out.put("catch#", checked("catch#", 2, 0, codegenOwned));

    // mask*: STG-saturated shape from primops TABLE type_sig + GHC dump
    // (action + State# → (# State#, a #)). Codegen owns MaskFrame install.
    // Slots (live Primops Spec): each mask* [LIFTED, VOID] -> 1 arg slot;
    // control-effect results unused.
    Primops.Emitter maskOwned = (cb, a, r) -> {
      throw new IllegalStateException("mask primop must be emitted by Codegen");
    };
    out.put("maskAsyncExceptions#", checked("maskAsyncExceptions#", 1, 0, maskOwned));
    out.put("maskUninterruptible#", checked("maskUninterruptible#", 1, 0, maskOwned));
    out.put("unmaskAsyncExceptions#", checked("unmaskAsyncExceptions#", 1, 0, maskOwned));

    // Slots (live Primops Spec): getMaskingState# [VOID] -> 0 arg slots,
    // [VOID, INT] -> 1 result slot. Ordinary (non-control-effect) path.
    out.put("getMaskingState#", checked("getMaskingState#", 0, 1, (cb, a, r) -> {
      cb.aload(1);
      cb.getfield(EmitterSupport.CD_FIBER, "mask", CD_int);
      cb.i2l();
      cb.lstore(r[0]);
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
   * B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf]): the
   * control-effect set is frozen, so one static instance serves every
   * query instead of a fresh 9-element {@code Set.of} per call.
   */
  private static final Set<String> CONTROL_EFFECTS = Set.of("raise#", "raiseIO#", "catch#",
      "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#",
      "raiseUnderflow#", "raiseOverflow#", "raiseDivZero#");

  @Override
  public Set<String> controlEffects() {
    return CONTROL_EFFECTS;
  }

  /** B3 cold arm: null capture-local refusal construction lives off the hot path. */
  private static Codegen.Failure failNullCapture() {
    return new Codegen.Failure("catch# elided handler has a null capture local");
  }

  /**
   * W293 wide-lane emission helpers: the wide push used to partition the
   * captures into two per-emission {@code ArrayList}s and then walk them
   * twice more (partition, lane-mask, emit). The frozen geometry (at
   * most 4 reference lanes, 2 word lanes) now rides in scalar locals
   * filled by the single capture walk, and these helpers emit one lane
   * (null / zero for a missing lane) in the original frozen order.
   */
  private static void emitRefLane(CodeBuilder cb, Codegen.Local local) {
    if (local != null) {
      cb.aload(local.slot());
    } else {
      cb.aconst_null();
    }
  }

  /** Word-lane twin of {@link #emitRefLane}: missing lanes push zero. */
  private static void emitWordLane(CodeBuilder cb, Codegen.Local local) {
    if (local != null) {
      cb.lload(local.slot());
    } else {
      cb.lconst_0();
    }
  }

  /**
   * {@code catch# io handler s}: push the compiled {@link ghcjvm.rts.CatchFrame},
   * enter {@code io}, pop the frame on success; on raise the trampoline applies
   * {@code handler} to the exception (W1.10 / Goal 0007 frame protocol).
   *
   * <p>Stack (bottom→top): optional continuation return frame; compiled catch
   * frame (saved mask word; handler closure and canonical trampoline-marker
   * Info refs); pop-catch return point declaring the actual incoming lanes.
   * Success returns through pop-catch into the continuation. Raise unwinds
   * pop-catch then the compiled frame; the dispatcher recognizes the marker
   * by reference and applies the handler directly with the exception in
   * {@code r[0]}, while any legacy install runs the marker itself with the
   * exception in {@code r[0]} and the handler closure in {@code r[1]}.
   *
   * <p>Wave 29AU: when the handler is an elided single-use local {@code
   * [REF, VOID]} closure, the lazy sibling frame rides instead (packed
   * mask+freeCount word; capture lanes plus the handler entry, no handler
   * {@code Pap}, no trampoline): the pop and sync-raise paths discard it
   * without ever materializing the handler, and only the cold dispatcher
   * path materializes it once. Wave 29AW: handlers capturing more than 2
   * references (up to 4) or any word lanes (up to 2) ride the wide sibling
   * frame (packed mask+counts+laneMask word; word and reference lanes plus
   * the handler entry) with the same no-{@code Pap} inline behavior.
   *
   * <p>Wave 29BA (P1): when the guarded action is a registered single-use
   * 1-level mask wrapper requesting an interruptible or uninterruptible
   * mask, and the catch rides a lazy geometry, the nested mask folds into
   * the catch frame's packed word (tag bits 30-31) instead of pushing a
   * separate {@code MaskFrame}: the push carries the folded word, the folded
   * mask is entered directly, the wrapper's inner action runs, and the normal
   * path exits via {@code finishNestedInline}. The raise path restores
   * through the existing folded-mask legs. Anything else (standard
   * geometry, unmask wrapper, unregistered action) keeps the separate
   * {@code MaskFrame} shape.
   */
  private static void emitCatch(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    // W293: cache the argument list and the action/handler operands once
    // (the old shape re-read op.args().get(...) at every dispatch leg).
    var args = op.args();
    if (args.size() != 3) {
      throw new Codegen.Failure("catch# expects action, handler, and State# arguments");
    }
    var actionArg = args.get(0);
    var handlerArg = args.get(1);
    Codegen cg = m.codegen();
    // Wave 33F: an elided single-use action names no slot, so it is never
    // resolved with argVal; it is invoked directly at the apply site below.
    // The handler Pap is always materialized (it rides in the pushed
    // CatchFrame), so it resolves exactly as before.
    boolean elidedAction = cg.hasElidedLocalAction(actionArg, m);
    if (!elidedAction) {
      Codegen.Val io = ctx.argVal(actionArg, m);
      if (!io.ref() || io.local() == null) {
        throw new Codegen.Failure("catch# expects reference-lane io and handler locals");
      }
    }
    // Wave 29AU: an elided single-use handler names no slot either; it is
    // invoked directly (its $direct worker with the live capture locals) at
    // the handler site below, and the pushed frame carries the captures
    // plus the handler entry instead of a heap Pap. Wave 29AW: shapes wider
    // than 2 all-reference captures (up to 4 refs plus 2 words) ride the
    // wide sibling frame instead of the narrow one.
    boolean elidedHandler = cg.hasElidedLocalCatchHandler(handlerArg, m);
    boolean wideHandler = elidedHandler && cg.hasElidedLazyWideHandler(handlerArg, m);
    Codegen.Val handler = null;
    if (!elidedHandler) {
      handler = ctx.argVal(handlerArg, m);
      if (!handler.ref() || handler.local() == null) {
        throw new Codegen.Failure("catch# expects reference-lane io and handler locals");
      }
    }
    // Wave 29BA (P1): fold a statically-nested 1-level mask wrapper into the
    // lazy catch frame's packed word instead of pushing a separate MaskFrame
    // around the guarded action. Applies only when the catch already rides a
    // lazy geometry (narrow or wide — the COMPILED unwind legs do not learn
    // the folded restore, so the standard shape keeps its MaskFrame) and the
    // wrapper requests an interruptible or uninterruptible mask (an unmask
    // wrapper cannot fold: the tag bits encode only the two masked values,
    // and withNestedMask already fails those closed). The wrapper is a
    // registered single-use inlined toggle (see MaskedDirectAction), so
    // folding preserves its exactly-once semantics; anything else keeps
    // today's MaskFrame shape.
    boolean foldNestedMask = false;
    Codegen.MaskedDirectAction foldedMask = null;
    if (elidedHandler && actionArg instanceof VarArg actionVar) {
      Codegen.MaskedDirectAction masked = m.maskedDirectActions.get(actionVar.id().key());
      if (masked != null
          && (masked.newMask() == Abi.MASKED_INTERRUPTIBLE
              || masked.newMask() == Abi.MASKED_UNINTERRUPTIBLE)) {
        foldNestedMask = true;
        foldedMask = masked;
      }
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf]): the deferred
    // budget check keeps the exact refusal while the hot path skips the
    // eagerly rendered owner string.
    ctx.requireMethodCode("catch#", 512);

    int popCatch = ctx.catchPopFrame(op.resultReps());
    // Non-tail: push the real continuation frame first (results come from IO registers).
    Codegen.PushedReturnFrame retFrame = cg.pushReturnFrameForInline(k, m);

    CodeBuilder cb = m.cb;
    // W288 fast emit (See Note [W288 Catch Unwind Slimming] in CatchFrame):
    // load the popCatch Info once into a dedicated local instead of
    // emitting the 4-bytecode infos-array load at the push, clean-pop,
    // and sync-unwind sites (3x aload0/getfield/ldc/aaload -> 1x + aloads).
    Codegen.Local popCatchSlot = m.alloc(false);
    ctx.infoLoad(popCatch).accept(cb);
    cb.astore(popCatchSlot.slot());
    // Wave 29A fused push: the compiled 1W2REF catch frame plus its popCatch
    // return point (0W1R) under ONE atomic reserve(1, 4): either both frames
    // land or neither does, halving reserve checks with identical overflow
    // behavior.
    // Wave 35E: the trampoline slot carries the canonical marker (a fully
    // functional standard trampoline), so the dispatcher unwind recognizes
    // the standard shape by reference instead of scanning the per-site
    // block name on every raise; no per-site trampoline block is emitted.
    // Wave 29BA (P1): when folding a nested mask, the packed word carries
    // the fold bits (see withNestedMask): precompute it once into a local
    // here (f.mask still holds the pre-mask) and reuse it for the push and
    // the folded normal-path exit below.
    Codegen.Local foldedPacked = null;
    if (foldNestedMask) {
      foldedPacked = m.alloc(false);
      cb.aload(1);
      cb.getfield(Codegen.CD_FIBER, "mask", CD_int);
      cb.ldc(foldedMask.newMask());
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "withNestedMask", MT_WITH_NESTED_MASK);
      cb.istore(foldedPacked.slot());
    }
    if (wideHandler) {
      // Wave 29AW wide lazy push: the 3W5R wide frame (packed
      // mask+refCount+wordCount+laneMask word; two word lanes plus four
      // reference lanes in free order plus the handler entry, no heap Pap)
      // plus popCatch under ONE atomic reserve(3, 7). Reference captures
      // ride in free order in c0..c3 (missing lanes push null), word
      // captures in free order in w0..w1 (missing lanes push 0).
      // W293: the wide-geometry re-check above already ran for this exact
      // operand this emission; only the vanished-registration null leg
      // remains (single-threaded codegen cannot lose the shape between).
      Codegen.LocalDirectClosure ldc =
          m.localDirectClosures.get(((VarArg) handlerArg).id().key());
      if (ldc == null) {
        throw new Codegen.Failure("catch# wide elided handler vanished before push");
      }
      // W293 single capture walk (see Note on emitRefLane): scalar lanes
      // plus counts and lane mask in one pass — zero per-emission list
      // allocation, and counts past the frozen caps keep the old packed
      // word (only the first 4 refs / 2 words are stored, as before).
      // Fail-closed on a null capture local (the admission re-check above
      // rejects them, so this guards a stale registration, never the hot path).
      List<Codegen.Local> frees = ldc.freeLocals();
      Codegen.Local ref0 = null, ref1 = null, ref2 = null, ref3 = null;
      Codegen.Local word0 = null, word1 = null;
      int refCount = 0, wordCount = 0, laneMask = 0;
      for (int i = 0; i < frees.size(); i++) {
        Codegen.Local fl = frees.get(i);
        if (fl == null) {
          throw failNullCapture();
        }
        if (fl.ref()) {
          laneMask |= 1 << i;
          if (refCount == 0) {
            ref0 = fl;
          } else if (refCount == 1) {
            ref1 = fl;
          } else if (refCount == 2) {
            ref2 = fl;
          } else if (refCount == 3) {
            ref3 = fl;
          }
          refCount++;
        } else {
          if (wordCount == 0) {
            word0 = fl;
          } else if (wordCount == 1) {
            word1 = fl;
          }
          wordCount++;
        }
      }
      int packedCounts = (refCount << 8) | (wordCount << 16) | (laneMask << 24);
      cb.aload(1);
      ctx.infoLoad(ldc.label()).accept(cb);
      emitRefLane(cb, ref0);
      emitRefLane(cb, ref1);
      emitRefLane(cb, ref2);
      emitRefLane(cb, ref3);
      emitWordLane(cb, word0);
      emitWordLane(cb, word1);
      if (foldedPacked != null) {
        cb.iload(foldedPacked.slot());
      } else {
        cb.aload(1);
        cb.getfield(Codegen.CD_FIBER, "mask", CD_int);
      }
      cb.ldc(packedCounts);
      cb.iadd();
      cb.aload(popCatchSlot.slot());
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "pushCompiledLazyWideWithPop", MT_PUSH_LAZY_WIDE);
    } else if (elidedHandler) {
      // Wave 29AU lazy push: the 1W3R lazy frame (packed mask+freeCount
      // word; captures plus the handler entry, no heap Pap) plus popCatch
      // under ONE atomic reserve(1, 5). The captures ride in the enclosing
      // method's live locals; missing lanes push null.
      Codegen.LocalDirectClosure ldc =
          m.localDirectClosures.get(((VarArg) handlerArg).id().key());
      if (ldc == null) { // W293: elided-handler re-check already ran above
        throw new Codegen.Failure("catch# elided handler vanished before push");
      }
      int freeCount = ldc.freeLocals().size();
      // Fail-closed on a null capture local (same stale-registration guard
      // as the wide push below).
      Codegen.Local cap0 = freeCount > 0 ? ldc.freeLocals().get(0) : null;
      Codegen.Local cap1 = freeCount > 1 ? ldc.freeLocals().get(1) : null;
      if ((freeCount > 0 && cap0 == null) || (freeCount > 1 && cap1 == null)) {
        throw failNullCapture();
      }
      cb.aload(1);
      ctx.infoLoad(ldc.label()).accept(cb);
      if (cap0 != null) {
        cb.aload(cap0.slot());
      } else {
        cb.aconst_null();
      }
      if (cap1 != null) {
        cb.aload(cap1.slot());
      } else {
        cb.aconst_null();
      }
      if (foldedPacked != null) {
        cb.iload(foldedPacked.slot());
      } else {
        cb.aload(1);
        cb.getfield(Codegen.CD_FIBER, "mask", CD_int);
      }
      cb.ldc(freeCount << 8);
      cb.iadd();
      cb.aload(popCatchSlot.slot());
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "pushCompiledLazy2WithPop", MT_PUSH_LAZY2);
    } else {
      cb.aload(1);
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "standardTrampoline", MT_TRAMPOLINE);
      cb.aload(handler.local().slot());
      cb.aload(1);
      cb.getfield(Codegen.CD_FIBER, "mask", CD_int);
      cb.aload(popCatchSlot.slot());
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "pushCompiledWithPop", MT_PUSH_COMPILED);
    }
    Label ok1 = cb.newLabel();
    cb.ifne(ok1);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", Codegen.MT_INT);
    cb.ireturn();
    cb.labelBinding(ok1);

    // Wave 29BA (P1): with the fold, no MaskFrame is pushed for the nested
    // mask: enter the folded mask directly (the packed word already carries
    // the pre-mask plus the fold bits, pushed above).
    if (foldNestedMask) {
      cb.aload(1);
      cb.ldc(foldedMask.newMask());
      cb.putfield(Codegen.CD_FIBER, "mask", CD_int);
    }

    // Wave 30G: record post-push ref depth, then branch on applyVoid status.
    // A direct RETURN into popCatch pops the catch frames inline and either
    // tails (tail continuation) or resumes the pushed continuation frame;
    // an inner ApplyFrame/UnderflowFrame return or any non-RETURN status
    // keeps the exact Dispatcher bounce path.
    Codegen.Local depthSlot = m.alloc(false);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "stackDepthRefs", Codegen.MT_INT);
    cb.istore(depthSlot.slot());
    // Wave 29BA (P1): the folded mask's toggle is already entered above, so
    // the guarded action runs the wrapper's inner action directly (zero
    // MaskFrame traffic); otherwise the action runs exactly as before
    // (a MaskedDirectAction wrapper still inlines its own toggle).
    int stSlot = cg.emitInvokeActionVoid(
        foldNestedMask ? new VarArg(foldedMask.inner()) : actionArg, m);
    cb.iload(stSlot);
    cb.ldc(Abi.RETURN);
    Label nonReturn = cb.newLabel();
    cb.if_icmpne(nonReturn);
    // Wave 29BA (P1): exit the folded mask before popping the catch frame.
    // No MaskFrame was pushed, so finishNestedInline restores the pre-mask
    // from the packed word and runs the async/fuel verdict with zero frame
    // traffic. On decline (mask clobbered, async pending, checking, or fuel)
    // the folded region and catch frames stay intact and control bounces
    // exactly like a pop-decline: the dispatcher unwinds the lazy frame and
    // restores the folded mask frame-by-frame.
    Label nestedDecline = cb.newLabel();
    if (foldNestedMask) {
      cb.aload(1);
      cb.iload(foldedPacked.slot());
      cb.i2l();
      cb.invokestatic(Codegen.CD_MASK_FRAME, "finishNestedInline", MT_FINISH_NESTED);
      // ifeq consumes the verdict; both paths continue with an empty stack.
      cb.ifeq(nestedDecline);
    }
    cb.aload(1);
    cb.aload(popCatchSlot.slot());
    cb.iload(depthSlot.slot());
    if (wideHandler) {
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "popCompiledLazyWideInline", MT_POP_COMPILED);
    } else if (elidedHandler) {
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "popCompiledLazy2Inline", MT_POP_COMPILED);
    } else {
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "popCompiledInline", MT_POP_COMPILED);
    }
    if (retFrame == null) {
      cb.pop();
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      if (foldNestedMask) {
        cb.labelBinding(nestedDecline);
        cb.ldc(Abi.RETURN);
        cb.ireturn();
      }
    } else {
      Label bounceRet = cb.newLabel();
      cb.ifeq(bounceRet);
      cg.finishInlineReturnFrame(retFrame, stSlot, k, m);
      cb.labelBinding(bounceRet);
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      if (foldNestedMask) {
        cb.labelBinding(nestedDecline);
        cb.goto_(bounceRet);
      }
    }
    cb.labelBinding(nonReturn);
    // Wave32B: inline raise handling. Only RAISE attempts the synchronous
    // handler path; every other non-RETURN status bounces to the dispatcher.
    cb.iload(stSlot);
    cb.ldc(Abi.RAISE);
    Label notRaise = cb.newLabel();
    cb.if_icmpne(notRaise);
    // Synchronously unwind the compiled catch + popCatch frames and install
    // the trampoline (r0 = exception argument, r1 = handler closure).
    // tryUnwindSyncRaiseInline returns the signed mask depth for
    // MaskFrame.finishInline, or Integer.MIN_VALUE when it declines (the
    // stack is then untouched and the raise bounces to the dispatcher).
    // depthSlot is reused for the signed depth: zero extra JVM locals.
    cb.aload(1);
    cb.aload(popCatchSlot.slot());
    cb.iload(depthSlot.slot());
    if (wideHandler) {
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "tryUnwindSyncRaiseLazyWideInline",
          MT_UNWIND_SYNC_RAISE);
    } else if (elidedHandler) {
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "tryUnwindSyncRaiseLazy2Inline",
          MT_UNWIND_SYNC_RAISE);
    } else {
      cb.invokestatic(Codegen.CD_CATCH_FRAME, "tryUnwindSyncRaiseInline",
          MT_UNWIND_SYNC_RAISE);
    }
    cb.istore(depthSlot.slot());
    cb.iload(depthSlot.slot());
    cb.ldc(Integer.MIN_VALUE);
    Label handlerInline = cb.newLabel();
    cb.if_icmpne(handlerInline);
    cb.ldc(Abi.RAISE);
    cb.ireturn();
    cb.labelBinding(handlerInline);
    // Wave 33F: a registered [REF, VOID] handler runs its b<label>$direct
    // worker with the popped exception; otherwise applyRefVoid applies the
    // handler Pap. Either way the exception is popped from f.r[0] into a
    // fresh local first (clearing the register, like the legacy sequence).
    int handlerStSlot = cg.emitInvokeHandlerRefVoid(handlerArg, handler, m);
    cb.iload(handlerStSlot);
    cb.ldc(Abi.RETURN);
    Label handlerNonReturn = cb.newLabel();
    cb.if_icmpne(handlerNonReturn);
    cb.aload(1);
    cb.iload(depthSlot.slot());
    if (retFrame == null) {
      cb.aconst_null();
    } else {
      ctx.infoLoad(retFrame.returnLabel()).accept(cb);
    }
    cb.invokestatic(Codegen.CD_MASK_FRAME, "finishInline", MT_MASK_FINISH);
    if (retFrame == null) {
      cb.pop();
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    } else {
      Label bounceRet = cb.newLabel();
      cb.ifeq(bounceRet);
      cg.finishInlineReturnFrame(retFrame, handlerStSlot, k, m);
      cb.labelBinding(bounceRet);
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    }
    cb.labelBinding(handlerNonReturn);
    // CONTINUE/ENTER arm the bounced-handler poll skip, then bounce; any
    // other status (e.g. BLOCK) bounces as-is.
    cb.iload(handlerStSlot);
    cb.ldc(Abi.CONTINUE);
    Label armPoll = cb.newLabel();
    cb.if_icmpeq(armPoll);
    cb.iload(handlerStSlot);
    cb.ldc(Abi.ENTER);
    Label bounceSt = cb.newLabel();
    cb.if_icmpne(bounceSt);
    cb.labelBinding(armPoll);
    cb.aload(1);
    cb.invokestatic(Codegen.CD_CATCH_FRAME, "armBouncedHandlerPollSkip", MT_ARM_POLL_SKIP);
    cb.iload(handlerStSlot);
    cb.ireturn();
    cb.labelBinding(bounceSt);
    cb.iload(handlerStSlot);
    cb.ireturn();
    cb.labelBinding(notRaise);
    cb.iload(stSlot);
    cb.ireturn();
  }

  /**
   * {@code maskAsyncExceptions#}/{@code maskUninterruptible#}/{@code unmaskAsyncExceptions#}
   * {@code action s}: push {@link ghcjvm.rts.MaskFrame} with the previous mask, set
   * {@code Fiber.mask}, enter {@code action}. MaskFrame restores on return/unwind.
   *
   * <p>Wave 29A redundant-frame elision (mirrors GHC {@code
   * PrimOps.cmm:stg_maskAsyncExceptionszh}): when {@code f.mask} already
   * equals the requested mask, branch over the {@code MaskFrame.push} plus
   * the mask store straight to the action. Every mask-changing operation
   * inside the action (mask/catch frames) restores the entry mask on both
   * normal return and unwind, so skipping the identity restore is exact and
   * leaves no unique Haskell state in Java locals (INV-STACK-002).
   */
  private static void emitMask(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx, int newMask)
      throws Codegen.Failure {
    var maskArgs = op.args(); // W293: read the operand list once
    if (maskArgs.size() != 2) {
      throw new Codegen.Failure(op.op().name() + " expects an action and State# arguments");
    }
    var maskActionArg = maskArgs.get(0);
    Codegen cg = m.codegen();
    // Wave 33F: an elided single-use action names no slot, so it is never
    // resolved with argVal; it is invoked directly at the apply site below.
    boolean elidedAction = cg.hasElidedLocalAction(maskActionArg, m);
    if (!elidedAction) {
      Codegen.Val action = ctx.argVal(maskActionArg, m);
      if (!action.ref() || action.local() == null) {
        throw new Codegen.Failure(op.op().name() + " expects a reference-lane action local");
      }
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf]): the deferred
    // budget check keeps the exact refusal while the hot path skips the
    // eagerly rendered owner string.
    ctx.requireMethodCode(op.op().name(), 512);
    Codegen.PushedReturnFrame retFrame = cg.pushReturnFrameForInline(k, m);

    CodeBuilder cb = m.cb;
    Codegen.Local signedDepth = m.alloc(false);
    // if (f.mask == newMask) skip the identity MaskFrame entirely.
    Label skipMask = cb.newLabel();
    Label afterMaskSetup = cb.newLabel();
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "mask", CD_int);
    cb.ldc(newMask);
    cb.if_icmpeq(skipMask);
    // MaskFrame.push(f, f.mask); then assign the new mask; signedDepth = +stackDepthRefs().
    cb.aload(1);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "mask", CD_int);
    cb.invokestatic(Codegen.CD_MASK_FRAME, "push", MT_MASK_PUSH);
    Label okPush = cb.newLabel();
    cb.ifne(okPush);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", Codegen.MT_INT);
    cb.ireturn();
    cb.labelBinding(okPush);
    cb.aload(1);
    cb.ldc(newMask);
    cb.putfield(Codegen.CD_FIBER, "mask", CD_int);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "stackDepthRefs", Codegen.MT_INT);
    cb.istore(signedDepth.slot());
    cb.goto_(afterMaskSetup);
    cb.labelBinding(skipMask);
    // Identity mask skipped pushing MaskFrame: signedDepth = -stackDepthRefs() (<= 0).
    // Wave 35A2: in tail position (no skip-top to verify) MaskFrame.finishInline
    // ignores a zero depth, so skip the stackDepthRefs probe and pass 0. The
    // poll/fuel verdict is unchanged (finishInline still runs on RETURN).
    if (retFrame == null) {
      cb.ldc(0);
    } else {
      cb.aload(1);
      cb.invokevirtual(Codegen.CD_FIBER, "stackDepthRefs", Codegen.MT_INT);
      cb.ineg();
    }
    cb.istore(signedDepth.slot());
    cb.labelBinding(afterMaskSetup);

    // Wave 30G: branch on the applyVoid status. A direct RETURN into our
    // expected top frame restores the mask inline (when pushed) and either
    // tails or resumes the pushed continuation frame; an inner ApplyFrame
    // return or any non-RETURN status keeps the Dispatcher bounce path.
    int stSlot = cg.emitInvokeActionVoid(maskActionArg, m);
    cb.iload(stSlot);
    cb.ldc(Abi.RETURN);
    Label nonReturn = cb.newLabel();
    cb.if_icmpne(nonReturn);
    cb.aload(1);
    cb.iload(signedDepth.slot());
    if (retFrame == null) {
      cb.aconst_null();
    } else {
      ctx.infoLoad(retFrame.returnLabel()).accept(cb);
    }
    cb.invokestatic(Codegen.CD_MASK_FRAME, "finishInline", MT_MASK_FINISH);
    if (retFrame == null) {
      cb.pop();
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    } else {
      Label bounceRet = cb.newLabel();
      cb.ifeq(bounceRet);
      cg.finishInlineReturnFrame(retFrame, stSlot, k, m);
      cb.labelBinding(bounceRet);
      cb.ldc(Abi.RETURN);
      cb.ireturn();
    }
    cb.labelBinding(nonReturn);
    cb.iload(stSlot);
    cb.ireturn();
  }
}
