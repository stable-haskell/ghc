// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code allocationcounter} family: the two thread allocation-counter
 * setter primops over {@link ghcjvm.rts.AllocationCounterOps}.
 *
 * <p>Pinned shapes ({@code compiler/GHC/Builtin/primops.txt.pp:4039-4053}):
 * {@code setThreadAllocationCounter# :: Int64# -> State# RealWorld -> State#
 * RealWorld} and {@code setOtherThreadAllocationCounter# :: Int64# ->
 * ThreadId# -> State# RealWorld -> State# RealWorld}. Lane mapping: {@code
 * Int64#} rides the long lane, the {@code ThreadId#} holder rides the object
 * lane opaquely (never inspected or cast by generated code), and {@code
 * State# RealWorld} is zero-width ({@code VOID}, erased). The running fiber
 * is local slot 1 (the {@code myThreadId#} precedent).
 *
 * <p>Codegen-owned handlers (never plain emitters): the RTS entries can
 * refuse with {@link Abi#FAULT}, so each call needs status dispatch.
 * Straight-line like {@code closureSize#}: no bounce, no resume frame, no
 * parking. Each handler pushes the return frame when non-tail, dispatches
 * {@code FAULT} immediately, and delivers nothing on {@code RETURN} (both
 * results are {@code VOID}-only). No argument is checked by cast: the RTS
 * kind gates refuse precisely ({@code REFUSED}) while a {@code checkcast}
 * would throw an uncaught Java exception (the {@code HeapClosureFamily}
 * rationale).
 *
 * <p>Out of scope (stays refused; no rows here): the getter primops (foreign
 * prims, integrator-owned) and allocation <em>limit</em> enable/disable plus
 * limit-breach async delivery (no materialized-safe-point async delivery
 * exists on this RTS).
 *
 * <p>Pre-registration: the {@code Primops}, {@code Admission}, and {@code
 * Loader} rows plus table implemented-flags are coordinator-owned and land
 * at integration.
 */
public final class AllocationCounterFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "allocationcounter";
  }

  /** {@code setThreadAllocationCounter#}. */
  public static final String SET_CURRENT = "setThreadAllocationCounter#";
  /** {@code setOtherThreadAllocationCounter#}. */
  public static final String SET_OTHER = "setOtherThreadAllocationCounter#";

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put(SET_CURRENT, AllocationCounterFamily::emitSetCurrent);
    out.put(SET_OTHER, AllocationCounterFamily::emitSetOther);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.AllocationCounterOps");
  private static final MethodTypeDesc MT_SET_CURRENT = MethodTypeDesc.of(
      java.lang.constant.ConstantDescs.CD_int, Codegen.CD_FIBER,
      java.lang.constant.ConstantDescs.CD_long);
  private static final MethodTypeDesc MT_SET_OTHER = MethodTypeDesc.of(
      java.lang.constant.ConstantDescs.CD_int, Codegen.CD_FIBER,
      java.lang.constant.ConstantDescs.CD_long, java.lang.constant.ConstantDescs.CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, (cb, a, r) -> {
        throw new IllegalStateException("allocationcounter " + op + " must be emitted by Codegen");
      });
    }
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
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  /** B3-CODEGEN-CLOSURE cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failAllocationArity(String name, String expectation) {
    return new Codegen.Failure(name + " expects " + expectation);
  }

  /** B3-CODEGEN-CLOSURE cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failAllocationWord(String what) {
    return new Codegen.Failure(what + " expects a word local");
  }

  /** B3-CODEGEN-CLOSURE cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failAllocationRef(String what) {
    return new Codegen.Failure(what + " expects a reference local");
  }

  /** B3-CODEGEN-CLOSURE cold arm: missing-value refusal construction lives off the hot path. */
  private static Codegen.Failure failAllocationValue(String what) {
    return new Codegen.Failure(what + " has no value");
  }

  /** B3-CODEGEN-CLOSURE cold arm: result refusal construction lives off the hot path. */
  private static Codegen.Failure failAllocationResult(String name) {
    return new Codegen.Failure(name + " expects a void-only result");
  }

  /**
   * Fail-closed result gate: both setters deliver nothing ({@code VOID}-only
   * per the pinned Spec), so a site declaring any non-void, empty, or paired
   * result would silently drop or reinterpret it. Refuse before touching any
   * lane.
   */
  private static void checkVoidResults(OpE op, String name) throws Codegen.Failure {
    List<Rep> reps = handlerResults(op);
    if (reps.size() != 1 || reps.get(0) == null || !reps.get(0).isVoid()) {
      throw failAllocationResult(name);
    }
  }

  /*
   * Note [W207-01 AllocationCounter Handler Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The handlers below resolve the value/holder locals through
   * ctx.argVal, so a null carrier used to surface as the JVM's own
   * NullPointerException with no op attribution and a malformed
   * arg/result list as a raw bounds/NullPointerException far from the
   * offending primop site. Each entry therefore requires every carrier
   * non-null with the attributed op text (Objects.requireNonNull),
   * normalizes a null arg/result list to empty so the arity gates below
   * refuse instead of aliasing any valid shape, and bounds-checks every
   * resolved slot against [0, 0xFFFF] (JVMS max_locals is u2): a negative
   * or past-limit slot names no allocated method local and refuses here
   * instead of emitting a corrupt classfile. The (null, [], []) audit
   * probe — a null carrier or empty/null lists — refuses fail-closed
   * like every other hardened family. Valid shapes lower byte-identical
   * bodies.
   */
  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /** B3 cold slot-refusal builder lives off the hot path. */
  private static Codegen.Failure refuseSlot(String what, int slot) {
    return new Codegen.Failure(
        what + " slot index out of bounds: saw " + slot + ", want [0, 65535]");
  }

  /** Slot bounds gate: a resolved local must name an allocated method local. */
  private static int requireSlot(int slot, String what) throws Codegen.Failure {
    if (slot < 0 || slot > MAX_LOCAL) {
      throw refuseSlot(what, slot);
    }
    return slot;
  }

  /** Null-list normalization: a null arg list normalizes to empty (arity refuses below). */
  private static List<Arg> handlerArgs(OpE op) {
    List<Arg> args = op.args();
    return args == null ? List.of() : args;
  }

  /** Null-list normalization: a null result list normalizes to empty (result gate refuses below). */
  private static List<Rep> handlerResults(OpE op) {
    List<Rep> reps = op.resultReps();
    return reps == null ? List.of() : reps;
  }

  /** Resolve a word-lane argument to its local, materializing constants. */
  private static int wordArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (v.local() != null) {
      if (v.ref()) {
        throw failAllocationWord(what);
      }
      return requireSlot(v.local().slot(), what);
    }
    if (v.word() != null) {
      Codegen.Local t = m.alloc(false);
      m.cb.ldc(v.word());
      m.cb.lstore(t.slot());
      return requireSlot(t.slot(), what);
    }
    throw failAllocationValue(what);
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (!v.ref() || v.local() == null) {
      throw failAllocationRef(what);
    }
    return requireSlot(v.local().slot(), what);
  }

  /** Dispatch a straight-line RTS status on the stack: {@code FAULT} returns. */
  private static void dispatchSimple(CodeBuilder cb) {
    Label notFault = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(notFault);
    cb.ireturn();
    cb.labelBinding(notFault);
    cb.pop();
  }

  /** Shared VOID-result tail: {@code RETURN} now when non-tail, else deliver nothing. */
  private static void deliverVoid(CodeBuilder cb, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    if (!(k instanceof Codegen.Tail)) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(), k, m);
  }

  /**
   * A trailing {@code State#} token the pinned JSTG threads explicitly: a
   * zero-width local, or the unslotted {@code void#}/{@code realWorld#}
   * globals from {@code GHC.Internal.Prim}. Anything else at the token
   * position refuses (the value would be silently ignored otherwise).
   */
  private static boolean trailingStateToken(List<Arg> args, int i, Codegen.Method m) {
    if (!(args.get(i) instanceof VarArg va)) {
      return false;
    }
    if (va.id().isLocal()) {
      return m.zeroWidth.contains(va.id().key());
    }
    if (m.locals.containsKey(va.id().key())) {
      return false;
    }
    String name = va.id().name();
    return ("void#".equals(name) || "realWorld#".equals(name))
        && "GHC.Internal.Prim".equals(va.id().module())
        && "ghc-internal".equals(va.id().unit());
  }

  /**
   * {@code setThreadAllocationCounter#}: {@code Int64# -> State# RealWorld ->
   * State# RealWorld}. Straight-line: {@code aload 1; lload value;
   * setCurrent(Fiber;J)I}; FAULT dispatches, RETURN delivers nothing. The
   * handler accepts the value alone (direct-harness shape) or the value plus
   * the trailing state token (pinned JSTG shape); the token carries no value
   * and is validated, never loaded. Any non-void, empty, or paired declared
   * result refuses (nothing is delivered, so nothing may be declared).
   */
  private static void emitSetCurrent(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    Objects.requireNonNull(op, "allocationcounter " + SET_CURRENT + " op must not be null");
    Objects.requireNonNull(k, "allocationcounter " + SET_CURRENT + " continuation must not be null");
    Objects.requireNonNull(m, "allocationcounter " + SET_CURRENT + " method must not be null");
    Objects.requireNonNull(ctx, "allocationcounter " + SET_CURRENT + " context must not be null");
    List<Arg> args = handlerArgs(op);
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(SET_CURRENT, 192);
    if (args.size() != 1 && !(args.size() == 2 && trailingStateToken(args, 1, m))) {
      throw failAllocationArity(SET_CURRENT, "one argument and the state token");
    }
    checkVoidResults(op, SET_CURRENT);
    int value = wordArg(ctx, args, 0, m, SET_CURRENT + " value");
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.lload(value);
    cb.invokestatic(CD_OPS, "setCurrent", MT_SET_CURRENT);
    dispatchSimple(cb);
    deliverVoid(cb, k, m, ctx);
  }

  /**
   * {@code setOtherThreadAllocationCounter#}: {@code Int64# -> ThreadId# ->
   * State# RealWorld -> State# RealWorld}. Straight-line: {@code aload 1;
   * lload value; aload holder; setOther(Fiber;JObject)I}; the holder passes
   * opaquely (no cast: the RTS kind gate refuses precisely); FAULT
   * dispatches, RETURN delivers nothing. The handler accepts value plus
   * holder (direct-harness shape) or those plus the trailing state token
   * (pinned JSTG shape); the token carries no value and is validated, never
   * loaded. Any non-void, empty, or paired declared result refuses (nothing
   * is delivered, so nothing may be declared).
   */
  private static void emitSetOther(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    Objects.requireNonNull(op, "allocationcounter " + SET_OTHER + " op must not be null");
    Objects.requireNonNull(k, "allocationcounter " + SET_OTHER + " continuation must not be null");
    Objects.requireNonNull(m, "allocationcounter " + SET_OTHER + " method must not be null");
    Objects.requireNonNull(ctx, "allocationcounter " + SET_OTHER + " context must not be null");
    List<Arg> args = handlerArgs(op);
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(SET_OTHER, 192);
    if (args.size() != 2 && !(args.size() == 3 && trailingStateToken(args, 2, m))) {
      throw failAllocationArity(SET_OTHER, "two arguments and the state token");
    }
    checkVoidResults(op, SET_OTHER);
    int value = wordArg(ctx, args, 0, m, SET_OTHER + " value");
    int holder = refArg(ctx, args, 1, m, SET_OTHER + " ThreadId#");
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.lload(value);
    cb.aload(holder);
    cb.invokestatic(CD_OPS, "setOther", MT_SET_OTHER);
    dispatchSimple(cb);
    deliverVoid(cb, k, m, ctx);
  }
}
