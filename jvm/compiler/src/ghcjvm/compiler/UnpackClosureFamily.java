// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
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
 * The {@code unpackclosure} family (Goal 0028 slice): the partial
 * {@code unpackClosure#} primop over {@link
 * ghcjvm.rts.UnpackClosureOps}.
 *
 * <p>Shape: {@code a -> (# Addr#, ByteArray#, Array# b #)} (one
 * lifted reference operand — plain {@code a}, deliberately not levpoly —
 * three reference results, {@code NoEffect}). The primop never enters or
 * forces its argument: the RTS
 * entry returns the pinned triple on the reference bank ({@code r[0]}
 * the {@code Addr#} info struct base, {@code r[1]} the whole-closure
 * {@code ByteArray#}, {@code r[2]} the payload {@code Array#}) or
 * refuses with {@code FAULT}.
 *
 * <p>Codegen-owned handler (never a plain emitter): the RTS entry can
 * refuse with {@link Abi#FAULT}, so the call needs status dispatch.
 * Straight-line like {@code deRefWeak#}: no bounce, no resume frame,
 * no parking. The handler pushes the return frame when non-tail,
 * dispatches {@code FAULT} immediately, and delivers {@code r[0..2]}
 * into the continuation on {@code RETURN}. No argument is checked by
 * cast: the RTS kind gates refuse precisely ({@code REFUSED}) while a
 * {@code checkcast} would throw an uncaught Java exception.
 *
 * <p>First profile only (the RTS slice's current legs): pointer-free
 * nonempty full-word {@code Int#}/{@code Word#}/{@code Double#}
 * constructors. Every other carrier refuses loudly in the RTS and
 * that refusal propagates here; this family adds no carrier, no
 * fallback bytes, and no native-equivalence claim beyond the
 * authored legs.
 *
 * <p>Pre-registration: the {@code Primops}, {@code Admission}, and
 * {@code Loader} rows plus table implemented-flags are
 * coordinator-owned and land at integration. The exact Spec row for
 * the integrator is {@code new Spec(1, 3, List.of(Rep.LIFTED),
 * List.of(Rep.ADDR, Rep.UNLIFTED, Rep.UNLIFTED), need(e,
 * "unpackClosure#"))} (see {@code UnpackClosureFamilyCheck}).
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code keySet}/{@code
 * Set.of}); the result triple builds with one {@code List.of} (no
 * growable {@code ArrayList}); and the refusing emitter keeps its exact
 * {@code IllegalStateException} contract (Codegen-owned dispatch cannot
 * live in a plain emitter).
 *
 * <p>w293-e04: the handler adopts the deferred budget
 * {@code CodegenCtx.requireMethodCode} and outlines every cold refusal
 * (see the w293-e04 trim note below), keeping the per-site emit body
 * free of eager owner rendering and string-concat refusals.
 */
public final class UnpackClosureFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "unpackclosure";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("unpackClosure#", UnpackClosureFamily::emitUnpackClosure);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.UnpackClosureOps");
  private static final MethodTypeDesc MT_UNPACK =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_Object);

  // B3 prim-misc static registries: the S3 gates query these per
  // instantiation, so fresh per-call sets would allocate with zero
  // information.
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();
  private static final Set<String> CODEGEN_OWNED = HANDLERS.keySet();

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, (cb, a, r) -> {
        throw new IllegalStateException("unpackclosure " + op + " must be emitted by Codegen");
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
    return CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  /*
   * Note [W207-01 UnpackClosure Handler Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The handler below resolves the closure local through ctx.argVal, so a
   * null carrier used to surface as the JVM's own NullPointerException
   * with no op attribution and a malformed arg/result list as a raw
   * bounds/NullPointerException far from the offending primop site. The
   * entry therefore requires every carrier non-null with the attributed
   * op text (Objects.requireNonNull), normalizes a null arg/result list
   * to empty so the arity gates below refuse instead of aliasing any
   * valid shape, and bounds-checks every resolved slot against
   * [0, 0xFFFF] (JVMS max_locals is u2): a negative or past-limit slot
   * names no allocated method local and refuses here instead of emitting
   * a corrupt classfile. The (null, [], []) audit probe — a null carrier
   * or empty/null lists — refuses fail-closed like every other hardened
   * family. Valid shapes lower byte-identical bodies.
   */
  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /** B3 cold slot-refusal builder lives off the hot path. */
  private static Codegen.Failure refuseSlot(String what, int slot) {
    return new Codegen.Failure(
        what + " slot index out of bounds: saw " + slot + ", want [0, 65535]");
  }

  /** Null-list normalization: a null arg list normalizes to empty (arity refuses below). */
  private static List<Arg> handlerArgs(OpE op) {
    List<Arg> args = op.args();
    return args == null ? List.of() : args;
  }

  /*
   * Note [W293 Unpack Hot Emit Trim]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * w293-e04: the emit handler's hot path carries only the deferred budget
   * check (`ctx.requireMethodCode`, one int compare; see CodegenCtx) and
   * the straight-line RTS call. Every refusal — arity, result count,
   * non-reference carrier, out-of-range slot — is outlined below, so no
   * string concatenation or exception construction inflates the emit body
   * that runs per `unpackClosure#` site. The `CodeBuilder` calls are
   * chained (each returns the builder) instead of repeated
   * statement-plus-pop calls, trimming host bytecode while emitting the
   * identical target sequence. Refusal types and texts are unchanged.
   */
  /** Cold arity/result gate: one argument and three results, exactly as before. */
  private static void requireShape(String name, List<Arg> args, OpE op) throws Codegen.Failure {
    if (args.size() != 1) {
      throw new Codegen.Failure(name + " expects one argument");
    }
    // Null result list refuses here instead of the JVM's own NPE (W207).
    if (op.resultReps() == null || op.resultReps().size() != 3) {
      throw new Codegen.Failure(name + " expects three results");
    }
    requireResultKinds(name, op.resultReps());
  }

  /*
   * Note [W295 Unpack Result Kind Gate]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Count alone admitted word lanes (`INT`) in the `Addr#` slot: the
   * handler then delivered reference values into word lanes and the
   * emitted bytecode failed JVM verification (validator-refused rows)
   * instead of a clean Codegen.Failure. Admission pins the exact Spec
   * lanes `ADDR, UNLIFTED, UNLIFTED`, so the handler now refuses any
   * other kind (or a null element) the same way, before any emission.
   */
  private static void requireResultKinds(String name, List<Rep> results)
      throws Codegen.Failure {
    Rep r0 = results.get(0);
    Rep r1 = results.get(1);
    Rep r2 = results.get(2);
    if (r0 == null || r0.kind() != Rep.Kind.ADDR
        || r1 == null || r1.kind() != Rep.Kind.UNLIFTED
        || r2 == null || r2.kind() != Rep.Kind.UNLIFTED) {
      throw new Codegen.Failure(name + " expects Addr#/reference/reference results");
    }
  }

  /** Cold refusal for a non-reference (or word-constant) closure carrier. */
  private static Codegen.Failure refuseNonRef(String name) {
    return new Codegen.Failure(name + " closure expects a reference local");
  }

  /** Cold slot-range gate; returns the slot unchanged when in bounds. */
  private static int requireSlot(String name, int slot) throws Codegen.Failure {
    if (slot < 0 || slot > MAX_LOCAL) {
      throw refuseSlot(name + " closure", slot);
    }
    return slot;
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String name)
      throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (!v.ref() || v.local() == null) {
      throw refuseNonRef(name);
    }
    return requireSlot(name, v.local().slot());
  }

  /** Dispatch a straight-line RTS status on the stack: {@code FAULT} returns. */
  private static void dispatchSimple(CodeBuilder cb) {
    Label notFault = cb.newLabel();
    cb.dup().ldc(Abi.FAULT).if_icmpne(notFault).ireturn().labelBinding(notFault).pop();
  }

  /** Read {@code f.r[index]} into a fresh reference local. */
  private static Codegen.Local readRef(CodeBuilder cb, Codegen.Method m, int index) {
    Codegen.Local r = m.alloc(true);
    cb.aload(1)
        .getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR)
        .ldc(index)
        .aaload()
        .astore(r.slot());
    return r;
  }

  /**
   * {@code unpackClosure#}: {@code a -> (# Addr#, ByteArray#,
   * Array# b #)}. Straight-line: the pinned triple arrives on {@code
   * r[0..2]}; never enters, never bounces.
   */
  private static void emitUnpackClosure(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "unpackClosure#";
    Objects.requireNonNull(op, "unpackclosure unpackClosure# op must not be null");
    Objects.requireNonNull(k, "unpackclosure unpackClosure# continuation must not be null");
    Objects.requireNonNull(m, "unpackclosure unpackClosure# method must not be null");
    Objects.requireNonNull(ctx, "unpackclosure unpackClosure# context must not be null");
    List<Arg> args = handlerArgs(op);
    // w293-e04: deferred budget (CodegenCtx.requireMethodCode) — the owner
    // pretty string is rendered only on the over-budget failure path.
    ctx.requireMethodCode(name, 192);
    requireShape(name, args, op);
    int closure = refArg(ctx, args, 0, m, name);
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1).aload(closure).invokestatic(CD_OPS, "unpack", MT_UNPACK);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN).ireturn();
      return;
    }
    // B3: one fixed-size triple (no growable ArrayList on the emit path).
    ctx.deliver(
        List.of(new Codegen.Val(readRef(cb, m, 0), null),
            new Codegen.Val(readRef(cb, m, 1), null),
            new Codegen.Val(readRef(cb, m, 2), null)),
        k,
        m);
  }
}
