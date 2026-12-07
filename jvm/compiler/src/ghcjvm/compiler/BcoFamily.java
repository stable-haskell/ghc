// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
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
 * The {@code bco} family (Goal 0028 slice {@code 0028-bco-dialect}): the REAL
 * first BCO dialect — partial {@code newBCO#} and {@code mkApUpd0#} over
 * {@link ghcjvm.rts.BcoOps}. PARTIAL DIALECT: exactly the two-op program
 * ({@code PUSH_G 0; ENTER}); no general interpreter, no Dispatcher ABI
 * change, no general-BCO claim.
 *
 * <p>Pinned signatures ({@code compiler/GHC/Builtin/primops.txt.pp}):
 * {@code newBCO# :: ByteArray# -> ByteArray# -> Array# a -> Int# ->
 * ByteArray# -> State# s -> (# State# s, BCO #)} ({@code ReadWriteEffect},
 * {@code out_of_line}); {@code mkApUpd0# :: BCO -> (# a #)} ({@code
 * out_of_line}, no state token).
 *
 * <p>Exact Spec shapes for the integrator-owned {@code Primops} registration
 * (do not register here; {@code Primops.java} is integrator-owned):
 * <ul>
 *   <li>{@code newBCO#}: {@code Spec(6, 2, [UNLIFTED, UNLIFTED, UNLIFTED,
 *       INT, UNLIFTED, VOID], [VOID, LIFTED], emitter)} — the four
 *       array/byte-array arguments are concrete unlifted pointers and the
 *       {@code BCO} result is lifted ({@code BoxedRep Lifted} in GHC 9.14;
 *       {@code sizeofByteArray#}/{@code newByteArray#} precedent:
 *       no {@code argRepPoly}; the {@code Array#} element lev-poly never
 *       crosses as its own position).</li>
 *   <li>{@code mkApUpd0#}: {@code Spec(1, 1, [LIFTED], [LIFTED], emitter)}
 *       with NO {@code resultRepPoly} arm — bare {@code a} is lifted-kind
 *       (genprimopcode alphaTyVarSpec/liftedTypeKind), not lev-poly. The
 *       old A1 bare-var rule ({@code tagToEnum#} precedent) is explicitly
 *       not copied into new rows.</li>
 * </ul>
 *
 * <p>Codegen-owned handlers (never plain emitters): both RTS entries can
 * refuse with {@link Abi#FAULT}, so the calls need status dispatch.
 * Null operands (a null {@code OpE}, arg list, arg element, or lane
 * value) fail closed with a naming {@code Codegen.Failure} instead of
 * escaping as a raw {@code NullPointerException}. A resolved negative
 * local slot fails closed the same way instead of escaping as a raw
 * classfile error or a {@code VerifyError} at load.
 * Straight-line like {@code deRefWeak#}: no bounce, no resume frame, no
 * parking — the RTS entries never enter, force, or park. The handlers push
 * the return frame when non-tail, dispatch {@code FAULT} immediately, and
 * deliver {@code r[0]} into the continuation on {@code RETURN}. No argument
 * is checked by cast: the RTS kind gates refuse precisely ({@code REFUSED})
 * while a {@code checkcast} would throw an uncaught Java exception. Neither
 * primop is a control effect.
 *
 * <p>Pre-registration: the {@code Primops}, {@code Admission}, and {@code
 * Loader} rows plus table implemented-flags are coordinator-owned and land
 * at integration.
 */
public final class BcoFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "bco";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("newBCO#", BcoFamily::emitNewBco);
    out.put("mkApUpd0#", BcoFamily::emitMkApUpd0);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.BcoOps");
  private static final MethodTypeDesc MT_NEW_BCO = MethodTypeDesc.of(
      CD_int, Codegen.CD_FIBER, CD_Object, CD_Object, CD_Object, CD_long, CD_Object);
  private static final MethodTypeDesc MT_MK_AP_UPD0 =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, (cb, a, r) -> {
        throw new IllegalStateException("bco " + op + " must be emitted by Codegen");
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

  /** B3-CODEGEN-STACK cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failBcoArity(String name, String expectation) {
    return new Codegen.Failure(name + " expects " + expectation);
  }

  /** B3-CODEGEN-STACK cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failBcoRef(String what) {
    return new Codegen.Failure(what + " expects a reference local");
  }

  /** B3-CODEGEN-STACK cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failBcoWord(String what) {
    return new Codegen.Failure(what + " expects a word local");
  }

  /** B3-CODEGEN-STACK cold arm: negative-slot refusal construction lives off the hot path. */
  private static Codegen.Failure failBcoSlot(String what) {
    return new Codegen.Failure(what + " has a negative local slot");
  }

  /**
   * Range-check a resolved local slot. A hand-built lane can carry a
   * negative slot past the ref/word lane gates; emitting {@code aload} /
   * {@code lload} on it would die later as a raw classfile
   * {@code IllegalArgumentException} (or a {@code VerifyError} at load), so
   * the lane fails closed here naming the primop instead.
   */
  private static int checkedSlot(int slot, String what) throws Codegen.Failure {
    if (slot < 0) {
      throw failBcoSlot(what);
    }
    return slot;
  }

  /** B3-CODEGEN-STACK cold arm: missing-value refusal construction lives off the hot path. */
  private static Codegen.Failure failBcoValue(String what) {
    return new Codegen.Failure(what + " has no value");
  }

  /**
   * B3-CODEGEN-STACK cold arm: null-operand refusal construction lives off
   * the hot path. A null {@code OpE}, a null arg list, a null arg element,
   * or a null lane value fails closed here naming the primop instead of
   * escaping as a raw {@code NullPointerException}.
   */
  private static Codegen.Failure failBcoNull(String what) {
    return new Codegen.Failure(what + " has a null operand");
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Arg a = args.get(i);
    if (a == null) {
      throw failBcoNull(what);
    }
    Codegen.Val v = ctx.argVal(a, m);
    if (v == null) {
      throw failBcoNull(what);
    }
    if (!v.ref() || v.local() == null) {
      throw failBcoRef(what);
    }
    return checkedSlot(v.local().slot(), what);
  }

  /** Resolve a word-lane argument to a slot, materializing constants (the delay# pattern). */
  private static int wordArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Arg a = args.get(i);
    if (a == null) {
      throw failBcoNull(what);
    }
    Codegen.Val v = ctx.argVal(a, m);
    if (v == null) {
      throw failBcoNull(what);
    }
    if (v.ref()) {
      throw failBcoWord(what);
    }
    if (v.local() != null) {
      return checkedSlot(v.local().slot(), what);
    }
    if (v.word() != null) {
      Codegen.Local t = m.alloc(false);
      m.cb.ldc(v.word());
      m.cb.lstore(t.slot());
      return t.slot();
    }
    throw failBcoValue(what);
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

  /** Read {@code f.r[0]} into a fresh reference local. */
  private static Codegen.Local readRef0(CodeBuilder cb, Codegen.Method m) {
    Codegen.Local r = m.alloc(true);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.iconst_0();
    cb.aaload();
    cb.astore(r.slot());
    return r;
  }

  /**
   * {@code newBCO#}: {@code ByteArray# -> ByteArray# -> Array# -> Int# ->
   * ByteArray# -> State# -> (# State#, BCO #)}. Straight-line: the BCO
   * arrives in {@code r[0]}; never enters, never bounces. The trailing
   * {@code State#} position is zero-width (Admission owns threading) and is
   * not consumed here.
   */
  private static void emitNewBco(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "newBCO#";
    if (op == null || op.args() == null) {
      throw failBcoNull(name);
    }
    List<Arg> args = op.args();
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 256);
    if (args.size() != 6) {
      throw failBcoArity(name, "instrs, literals, ptrs, arity, bitmap and State#");
    }
    int instrs = refArg(ctx, args, 0, m, name + " instrs");
    int lits = refArg(ctx, args, 1, m, name + " literals");
    int ptrs = refArg(ctx, args, 2, m, name + " ptrs");
    int arity = wordArg(ctx, args, 3, m, name + " arity");
    int bitmap = refArg(ctx, args, 4, m, name + " bitmap");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(instrs);
    cb.aload(lits);
    cb.aload(ptrs);
    cb.lload(arity);
    cb.aload(bitmap);
    cb.invokestatic(CD_OPS, "newBCO", MT_NEW_BCO);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null)), k, m);
  }

  /**
   * {@code mkApUpd0#}: {@code BCO -> (# a #)}. Straight-line: the updatable
   * AP thunk arrives in {@code r[0]}; never enters, never bounces (update,
   * black-hole, and unwind all belong to the EXISTING thunk machinery,
   * reached only when the thunk is later entered).
   */
  private static void emitMkApUpd0(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "mkApUpd0#";
    if (op == null || op.args() == null) {
      throw failBcoNull(name);
    }
    List<Arg> args = op.args();
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 192);
    if (args.size() != 1) {
      throw failBcoArity(name, "one argument");
    }
    int bco = refArg(ctx, args, 0, m, name + " bco");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(bco);
    cb.invokestatic(CD_OPS, "mkApUpd0", MT_MK_AP_UPD0);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null)), k, m);
  }
}
