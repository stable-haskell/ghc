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
import java.util.Set;

/**
 * The {@code heapaddr} family (Goal 0028 slice 0028-heapaddr): the bounded
 * {@code anyToAddr#} / {@code addrToAny#} identity round-trip over {@link
 * ghcjvm.rts.HeapAddrOps}.
 *
 * <p>Shapes: {@code anyToAddr# :: a -> State# RealWorld -> (# State#
 * RealWorld, Addr# #)} (two document args: the lifted value plus the
 * zero-width state token; two document results: state plus the managed
 * address) and {@code addrToAny# :: Addr# -> (# a_levpoly #)} (one address
 * operand, one lev-polymorphic boxed result). Neither primop enters or
 * forces anything: {@code anyToAddr#} wraps opaque identity, {@code
 * addrToAny#} inverts zero-offset managed addresses only, and every other
 * carrier refuses with {@code FAULT}.
 *
 * <p>Codegen-owned handlers (never plain emitters): the RTS entries can
 * refuse with {@link Abi#FAULT}, so both calls need status dispatch.
 * Straight-line like {@code deRefWeak#}: no bounce, no resume frame, no
 * parking. Each handler pushes the return frame when non-tail, dispatches
 * {@code FAULT} immediately, and delivers {@code r[0]} into the
 * continuation on {@code RETURN}. No argument is checked by cast: the RTS
 * kind gates refuse precisely ({@code REFUSED}) while a {@code checkcast}
 * would throw an uncaught Java exception.
 *
 * <p>Pre-registration: the {@code Primops}, {@code Admission}, and {@code
 * Loader} rows plus table implemented-flags are coordinator-owned and land
 * at integration.
 */
public final class HeapAddrFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "heapaddr";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("anyToAddr#", HeapAddrFamily::emitAnyToAddr);
    out.put("addrToAny#", HeapAddrFamily::emitAddrToAny);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.HeapAddrOps");
  /**
   * B3 unified descriptor: both round-trip entries share the frozen
   * {@code (Fiber, Object) -> int} status shape, so one constant serves
   * both call sites with zero behavior change.
   */
  private static final MethodTypeDesc MT_HEAPADDR_CALL =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /**
   * B3 hoisted codegen-owned set: one shared instance instead of a fresh
   * {@code keySet} view per query.
   */
  private static final Set<String> OWNED = Set.copyOf(HANDLERS.keySet());

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    // The refusal (exception construction plus message concat) is outlined
    // to {@link #refuseHeapAddrCodegen} so the hot lambda stays one static
    // call under the C2 325 B inline budget.
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, (cb, a, r) -> refuseHeapAddrCodegen(op));
    }
    return Map.copyOf(out);
  }

  /** B3 cold refusal: heapaddr plain-emitter misuse never builds class bytes. */
  private static void refuseHeapAddrCodegen(String op) {
    throw new IllegalStateException("heapaddr " + op + " must be emitted by Codegen");
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return OWNED;
  }

  /**
   * B3 hoisted empty set: one shared instance instead of a fresh
   * {@code Set.of()} per query.
   */
  private static final Set<String> NO_EFFECTS = Set.of();

  @Override
  public Set<String> controlEffects() {
    return NO_EFFECTS;
  }

  /** B3 cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failHeapAddrArity(String name, String expectation) {
    return new Codegen.Failure(name + " expects " + expectation);
  }

  /** B3 cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failHeapAddrRef(String name, String role) {
    return new Codegen.Failure(name + " " + role + " expects a reference local");
  }

  /** B3 cold arm: result-rep refusal construction lives off the hot path. */
  private static Codegen.Failure failHeapAddrResult(String name, String expectation) {
    return new Codegen.Failure(name + " expects " + expectation);
  }

  /** The single non-void result lane, or null when the count differs. */
  private static Rep singleNonVoidResult(OpE op) {
    List<Rep> reps = op.resultReps();
    Rep found = null;
    int count = 0;
    for (int i = 0, len = reps.size(); i < len; i++) {
      Rep r = reps.get(i);
      if (r == null || r.isVoid()) {
        continue;
      }
      found = r;
      count++;
    }
    return count == 1 ? found : null;
  }

  /**
   * Fail-closed result-rep gate for {@code anyToAddr#}: exactly one non-void
   * result lane of kind {@code ADDR} (the managed address; the zero-width
   * {@code State#} lane is elided from document reps). A site declaring a
   * word/reference result would otherwise deliver {@code r[0]} under the
   * wrong lane (CCallConv Addr# confusion at the foreign boundary).
   */
  private static void checkAnyToAddrResults(OpE op) throws Codegen.Failure {
    Rep lane = singleNonVoidResult(op);
    if (lane == null || lane.kind() != Rep.Kind.ADDR) {
      throw failHeapAddrResult("anyToAddr#", "one Addr# result");
    }
  }

  /**
   * Fail-closed result-rep gate for {@code addrToAny#}: exactly one
   * boxed-levity result ({@code LIFTED}/{@code UNLIFTED}/{@code BOXED},
   * mirroring the Admission narrowing). Any other lane would reinterpret the
   * restored reference bits (CgStaticPointers static-key confusion).
   */
  private static void checkAddrToAnyResult(OpE op) throws Codegen.Failure {
    Rep lane = singleNonVoidResult(op);
    if (lane == null
        || (lane.kind() != Rep.Kind.LIFTED
            && lane.kind() != Rep.Kind.UNLIFTED
            && lane.kind() != Rep.Kind.BOXED)) {
      throw failHeapAddrResult("addrToAny#", "one boxed (LIFTED/UNLIFTED/BOXED) result");
    }
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String name,
      String role) throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (!v.ref() || v.local() == null) {
      throw failHeapAddrRef(name, role);
    }
    return v.local().slot();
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
   * {@code anyToAddr#}: {@code a -> State# -> (# State#, Addr# #)}. The
   * value is argument 0; argument 1 is the zero-width state token (admission
   * checks its presence, codegen reads no slot for it). Straight-line: the
   * managed address arrives in {@code r[0]}; the input is never entered.
   */
  private static void emitAnyToAddr(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    checkAnyToAddrResults(op);
    emitRoundTrip(op, k, m, ctx, "anyToAddr#", "anyToAddr", "value", 2,
        "two arguments (value and State#)");
  }

  /**
   * {@code addrToAny#}: {@code Addr# -> (# a_levpoly #)}. Straight-line:
   * the exact original arrives in {@code r[0]}; non-provenance and
   * displaced addresses fault.
   */
  private static void emitAddrToAny(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    checkAddrToAnyResult(op);
    emitRoundTrip(op, k, m, ctx, "addrToAny#", "addrToAny", "address", 1, "one argument");
  }

  /**
   * B3 shared round-trip lowering: the two heap-addr primops differ only in
   * arity, RTS entry, and reference role; status dispatch plus result
   * delivery are one shape (same fiber call descriptor, same {@code r[0]}
   * delivery, same non-tail protocol).
   */
  private static void emitRoundTrip(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx,
      String name, String entry, String role, int arity, String arityExpectation)
      throws Codegen.Failure {
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);
    if (args.size() != arity) {
      throw failHeapAddrArity(name, arityExpectation);
    }
    int addr = refArg(ctx, args, 0, m, name, role);
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(addr);
    cb.invokestatic(CD_OPS, entry, MT_HEAPADDR_CALL);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null)), k, m);
  }
}
