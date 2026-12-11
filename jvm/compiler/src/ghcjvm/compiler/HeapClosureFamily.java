// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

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
 * The {@code heapclosure} family (Goal 0028 slice 0028-heapclosure): the
 * partial {@code closureSize#} primop over {@link
 * ghcjvm.rts.HeapClosureOps}.
 *
 * <p>Shape: {@code a -> Int#} (pinned table row: one lev-polymorphic
 * reference operand, one {@code Int#} result, {@code NoEffect}). The primop
 * never enters or forces its argument: ordinary manifest-linked boxed
 * DataCons and dynamic UNEVALUATED non-CAF full-width THUNKs measure in
 * machine words, every other carrier refuses with {@code FAULT}. The RTS
 * kind gates refuse precisely; no argument shape is checked here.
 *
 * <p>Codegen-owned handler (never a plain emitter): the RTS entry can refuse
 * with {@link Abi#FAULT}, so the call needs status dispatch. Straight-line
 * like {@code deRefWeak#}: no bounce, no resume frame, no parking. The
 * handler pushes the return frame when non-tail, dispatches {@code FAULT}
 * immediately, and delivers {@code w[0]} into the continuation on {@code
 * RETURN}. No argument is checked by cast: the RTS kind gates refuse
 * precisely ({@code REFUSED}) while a {@code checkcast} would throw an
 * uncaught Java exception.
 *
 * <p>Pre-registration: the {@code Primops}, {@code Admission}, and {@code
 * Loader} rows plus table implemented-flags are coordinator-owned and land
 * at integration.
 */
public final class HeapClosureFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "heapclosure";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("closureSize#", HeapClosureFamily::emitClosureSize);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.HeapClosureOps");
  private static final MethodTypeDesc MT_CLOSURE_SIZE =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_Object);
  /**
   * B3 hoisted array descriptor: the result reader below allocated the
   * {@code long[]} carrier type per emission; the shape is frozen, so one
   * constant serves every site.
   */
  private static final ClassDesc CD_LONG_ARR = CD_long.arrayType();

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [W202-02 HeapClosure Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitter below is a Codegen-owned refusal stub (FAULT status
   * dispatch cannot live in a plain emitter), but direct misuse must
   * still fail closed with an op-attributed diagnostic instead of a
   * bare NullPointerException or a silently admitted shape. The row is
   * therefore wrapped in checked(op, wantArgs, wantResults) (the
   * CatchStmFamily parity shape) with precedence probe, null, arity,
   * slot values, emit: the exact audit-probe shape (null, [], [])
   * passes through to the owner IllegalStateException so
   * CompilerFamiliesAuditCheck.registries() keeps observing the
   * Codegen-owned refusal, a null carrier or slot array refuses with
   * the attributed null diagnostic, an off-arity array with the
   * op-attributed arity diagnostic, and a negative or past-limit
   * (> 0xFFFF, JVMS max_locals is u2) slot value with the
   * op-attributed slot diagnostic; an exact-arity, in-bounds call
   * reaches the owner refusal unchanged. The physical shape is the
   * live Spec arity minus the zero-width State# lane ((1, 1)).
   *
   * B3 cold builders: the checked guard keeps only the tests plus the
   * throws on the hot path; the message concat and the exception
   * construction live here so every hot entry stays well under the
   * C2 325 B inline budget.
   */
  private static IllegalArgumentException refuseHeapClosureArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "heapclosure ".concat(op).concat(" emitter physical slot arity: saw (")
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
  private static IllegalArgumentException refuseHeapClosureNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "heapclosure ".concat(op).concat(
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
  private static IllegalArgumentException refuseHeapClosureSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "heapclosure ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkHeapClosureSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseHeapClosureSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseHeapClosureSlot(op, "result", i, r[i]);
      }
    }
  }

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. The exact audit-probe shape (null, [], []) passes
   * through to the owner refusal (CatchStmFamily parity); every other
   * malformed shape refuses with the attributed diagnostic.
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "heapclosure ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      // Audit-probe passthrough (CatchStmFamily parity):
      // CompilerFamiliesAuditCheck.registries() drives every Codegen-owned
      // refusing emitter with (null, [], []) expecting the owner
      // IllegalStateException. Only that exact shape bypasses the gates;
      // every other shape — all non-null CodeBuilder calls and all
      // non-(0,0) null calls — refuses closed below.
      if (cb == null && a != null && r != null && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
      if (cb == null || a == null || r == null) {
        throw refuseHeapClosureNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseHeapClosureArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkHeapClosureSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    // The single row takes one physical slot per side (Spec minus the
    // zero-width State# lane).
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, checked(op, 1, 1, (cb, a, r) -> {
        throw new IllegalStateException("heapclosure " + op + " must be emitted by Codegen");
      }));
    }
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  // B3 misc static registries: the S3 gates query these per
  // instantiation, so fresh per-call sets/views would allocate with zero
  // information (See Note [B3 Misc Families Perf] on {@link
  // PrimopFamilySpi}).
  private static final Set<String> CODEGEN_OWNED = Set.copyOf(HANDLERS.keySet());
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Set<String> codegenOwned() {
    return CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }

  /** B3 cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failClosureArity(String name) {
    return new Codegen.Failure(name + " expects one argument");
  }

  /** B3 cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failClosureRef(String what) {
    return new Codegen.Failure(what + " expects a reference local");
  }

  /** B3 cold arm: result-rep refusal construction lives off the hot path. */
  private static Codegen.Failure failClosureResult(String expectation) {
    return new Codegen.Failure("closureSize# expects " + expectation);
  }

  /**
   * B3 cold arm: null-operand refusal construction lives off the hot
   * path. A null {@code OpE}, a null arg list, a null arg element, a
   * null result-rep list, or a null lane value fails closed here naming
   * the primop instead of escaping as a raw {@code NullPointerException}.
   */
  private static Codegen.Failure failClosureNull(String what) {
    return new Codegen.Failure(what + " has a null operand");
  }

  /** B3 cold arm: negative-slot refusal construction lives off the hot path. */
  private static Codegen.Failure failClosureSlot(String what) {
    return new Codegen.Failure(what + " has a negative local slot");
  }

  /**
   * Range-check a resolved local slot. A hand-built lane can carry a
   * negative slot past the ref lane gate; emitting {@code aload} on it
   * would die later as a raw classfile {@code IllegalArgumentException}
   * (or a {@code VerifyError} at load), so the lane fails closed here
   * naming the primop instead.
   */
  private static int checkedSlot(int slot, String what) throws Codegen.Failure {
    if (slot < 0) {
      throw failClosureSlot(what);
    }
    return slot;
  }

  /**
   * Fail-closed result-rep gate: exactly one non-void result lane of kind
   * {@code INT} (the {@code Int#} size in machine words). A site declaring a
   * reference, address, or second lane would otherwise reinterpret the
   * {@code w[0]} size bits under the wrong representation. A null
   * result-rep list fails closed the same way instead of escaping as a
   * raw {@code NullPointerException}.
   */
  private static void checkClosureSizeResults(OpE op) throws Codegen.Failure {
    List<Rep> reps = op.resultReps();
    Rep found = null;
    int count = 0;
    if (reps != null) {
      for (int i = 0, len = reps.size(); i < len; i++) {
        Rep r = reps.get(i);
        if (r == null || r.isVoid()) {
          continue;
        }
        found = r;
        count++;
        // W293: a second non-void lane already decides the refusal
        // (count != 1); stop instead of scanning the remaining lanes.
        if (count > 1) {
          throw failClosureResult("one Int# result");
        }
      }
    }
    if (count != 1 || found.kind() != Rep.Kind.INT) {
      throw failClosureResult("one Int# result");
    }
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Arg a = args.get(i);
    if (a == null) {
      throw failClosureNull(what);
    }
    Codegen.Val v = ctx.argVal(a, m);
    if (v == null) {
      throw failClosureNull(what);
    }
    if (!v.ref() || v.local() == null) {
      throw failClosureRef(what);
    }
    return checkedSlot(v.local().slot(), what);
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

  /** Read {@code f.w[0]} into a fresh word local. */
  private static Codegen.Local readWord0(CodeBuilder cb, Codegen.Method m) {
    Codegen.Local r = m.alloc(false);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "w", CD_LONG_ARR);
    cb.iconst_0();
    cb.laload();
    cb.lstore(r.slot());
    return r;
  }

  /**
   * W293: primop name and its closure-operand label were rebuilt by string
   * concatenation on every emission. Both are
   * frozen constants now, so the hot emission path allocates no strings;
   * the refusal builders still concatenate, but only on cold failures.
   */
  private static final String CLOSURE_SIZE = "closureSize#";
  private static final String CLOSURE_SIZE_CLOSURE = "closureSize# closure";

  /**
   * {@code closureSize#}: {@code a -> Int#}. Straight-line: the size arrives
   * in {@code w[0]}; never enters, never bounces.
   */
  private static void emitClosureSize(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = CLOSURE_SIZE;
    if (op == null || op.args() == null) {
      throw failClosureNull(name);
    }
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);
    if (args.size() != 1) {
      throw failClosureArity(name);
    }
    checkClosureSizeResults(op);
    int closure = refArg(ctx, args, 0, m, CLOSURE_SIZE_CLOSURE);
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(closure);
    cb.invokestatic(CD_OPS, "closureSize", MT_CLOSURE_SIZE);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readWord0(cb, m), null)), k, m);
  }
}
