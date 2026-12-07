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
 * The {@code apstackval} family (Goal 0028 slice): the partial {@code
 * getApStackVal#} primop over {@link ghcjvm.rts.ApStackValOps}.
 *
 * <p>Shape: {@code a -> Int# -> (# Int#, b #)} (one lev-polymorphic reference
 * operand plus one {@code Int#} offset, one {@code Int#} flag plus one lifted
 * value, {@code out_of_line}, no {@code State#}). The primop never enters or
 * forces its argument: a non-{@code ApStack} input echoes {@code (0, input)}
 * with the offset unread, an entered {@code ApStack} echoes {@code (0, ap)}
 * (pinned native header semantics: entry whiteholes the header, so the header
 * check misses), while a direct un-entered {@code ApStack} carrier reads the
 * target-defined flat slot space ({@code (1, value)} for genuine lifted
 * closures in mapping, {@code FAULT} closed otherwise).
 *
 * <p>Codegen-owned handler (never a plain emitter): the RTS entry can refuse
 * with {@link Abi#FAULT}, so the call needs status dispatch. Straight-line
 * like {@code deRefWeak#}: no bounce, no resume frame, no parking. The
 * handler pushes the return frame when non-tail, dispatches {@code FAULT}
 * immediately, and delivers {@code w[0]}/{@code r[0]} into the continuation
 * on {@code RETURN}. No argument is checked by cast: the RTS kind gate
 * refuses precisely ({@code REFUSED}) while a {@code checkcast} would throw
 * an uncaught Java exception.
 *
 * <p>Arity contract: the live row is {@code Primops.registerApStackValFamily}
 * ({@code new Spec(2, 2, List.of(Rep.LIFTED, Rep.INT), List.of(Rep.INT,
 * Rep.LIFTED), ...)}), and the handler below re-checks the exact arity first:
 * any other argument count — or a null argument in either lane — fails closed
 * with {@link Codegen.Failure}, never a raw index or lane exception.
 */
public final class ApStackValFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "apstackval";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("getApStackVal#", ApStackValFamily::emitGetApStackVal);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.ApStackValOps");
  private static final MethodTypeDesc MT_GET =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_Object, CD_long);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [W202-02 ApStackVal Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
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
   * live Spec arity ((2, 2): no State# lane to elide).
   *
   * B3 cold builders: the checked guard keeps only the tests plus the
   * throws on the hot path; the message concat and the exception
   * construction live here so every hot entry stays well under the
   * C2 325 B inline budget.
   */
  private static IllegalArgumentException refuseApStackArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "apstackval ".concat(op).concat(" emitter physical slot arity: saw (")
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
  private static IllegalArgumentException refuseApStackNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "apstackval ".concat(op).concat(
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
  private static IllegalArgumentException refuseApStackSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "apstackval ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkApStackSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseApStackSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseApStackSlot(op, "result", i, r[i]);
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
          "apstackval ".concat(op).concat(" emitter body must not be null"));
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
        throw refuseApStackNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseApStackArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkApStackSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    // The single row takes two physical slots per side (the live Spec
    // shape (2, 2): no State# lane to elide).
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, checked(op, 2, 2, (cb, a, r) -> {
        throw new IllegalStateException("apstackval " + op + " must be emitted by Codegen");
      }));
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
  private static Codegen.Failure failApStackArity(String name) {
    return new Codegen.Failure(name + " expects two arguments");
  }

  /** B3-CODEGEN-STACK cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failApStackRef(String what) {
    return new Codegen.Failure(what + " expects a reference local");
  }

  /** B3-CODEGEN-STACK cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failApStackWord(String what) {
    return new Codegen.Failure(what + " expects a word local");
  }

  /** B3 cold arm: result-rep refusal construction lives off the hot path. */
  private static Codegen.Failure failApStackResult(String expectation) {
    return new Codegen.Failure("getApStackVal# expects " + expectation);
  }

  /**
   * B3 cold arm: null-operand refusal construction lives off the hot
   * path. A null {@code OpE}, a null arg list, a null arg element, a
   * null result-rep list, or a null lane value fails closed here naming
   * the primop instead of escaping as a raw {@code NullPointerException}.
   */
  private static Codegen.Failure failApStackNull(String what) {
    return new Codegen.Failure(what + " has a null operand");
  }

  /** B3 cold arm: negative-slot refusal construction lives off the hot path. */
  private static Codegen.Failure failApStackSlot(String what) {
    return new Codegen.Failure(what + " has a negative local slot");
  }

  /**
   * Range-check a resolved local slot. A hand-built lane can carry a
   * negative slot past the ref/word lane gates; emitting {@code aload} /
   * {@code lload} on it would die later as a raw classfile {@code
   * IllegalArgumentException} (or a {@code VerifyError} at load), so the
   * lane fails closed here naming the primop instead.
   */
  private static int checkedSlot(int slot, String what) throws Codegen.Failure {
    if (slot < 0) {
      throw failApStackSlot(what);
    }
    return slot;
  }

  /**
   * Fail-closed result-rep gate: exactly the two non-void result lanes
   * {@code [INT, LIFTED]} in order (the {@code Int#} flag in {@code w[0]}
   * and the lifted value in {@code r[0]}). A site declaring any other
   * shape would otherwise reinterpret the flag/value bits under the wrong
   * representation. A null result-rep list fails closed the same way
   * instead of escaping as a raw {@code NullPointerException}.
   */
  private static void checkGetApStackValResults(OpE op) throws Codegen.Failure {
    List<Rep> reps = op.resultReps();
    Rep first = null;
    Rep second = null;
    int count = 0;
    if (reps != null) {
      for (int i = 0, len = reps.size(); i < len; i++) {
        Rep r = reps.get(i);
        if (r == null || r.isVoid()) {
          continue;
        }
        if (count == 0) {
          first = r;
        } else if (count == 1) {
          second = r;
        }
        count++;
      }
    }
    if (count != 2 || first.kind() != Rep.Kind.INT || second.kind() != Rep.Kind.LIFTED) {
      throw failApStackResult("INT then LIFTED results");
    }
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Arg a = args.get(i);
    if (a == null) {
      throw failApStackNull(what);
    }
    Codegen.Val v = ctx.argVal(a, m);
    if (v == null) {
      throw failApStackNull(what);
    }
    if (!v.ref() || v.local() == null) {
      throw failApStackRef(what);
    }
    return checkedSlot(v.local().slot(), what);
  }

  /** Resolve a word-lane argument to its local, materializing constants. */
  private static int wordArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Arg a = args.get(i);
    if (a == null) {
      throw failApStackNull(what);
    }
    Codegen.Val v = ctx.argVal(a, m);
    if (v == null) {
      throw failApStackNull(what);
    }
    if (v.local() != null) {
      if (v.ref()) {
        throw failApStackWord(what);
      }
      return checkedSlot(v.local().slot(), what);
    }
    if (v.word() != null) {
      Codegen.Local l = m.alloc(false);
      m.cb.ldc(v.word());
      m.cb.lstore(l.slot());
      return l.slot();
    }
    throw failApStackWord(what);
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
    cb.getfield(Codegen.CD_FIBER, "w", CD_long.arrayType());
    cb.iconst_0();
    cb.laload();
    cb.lstore(r.slot());
    return r;
  }

  /** Read {@code f.r[0]} into a fresh reference local. */
  private static Codegen.Local readRef0(CodeBuilder cb, Codegen.Method m) {
    Codegen.Local r = m.alloc(true);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.ldc(0);
    cb.aaload();
    cb.astore(r.slot());
    return r;
  }

  /**
   * {@code getApStackVal#}: {@code a -> Int# -> (# Int#, b #)}. Straight-line:
   * the flag arrives in {@code w[0]} and the value in {@code r[0]}; never
   * enters, never bounces.
   */
  private static void emitGetApStackVal(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "getApStackVal#";
    if (op == null) {
      throw failApStackNull(name);
    }
    List<Arg> args = op.args();
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 256);
    if (args == null || args.size() != 2 || args.get(0) == null || args.get(1) == null) {
      throw failApStackArity(name);
    }
    checkGetApStackValResults(op);
    int closure = refArg(ctx, args, 0, m, name + " closure");
    int offset = wordArg(ctx, args, 1, m, name + " offset");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(closure);
    cb.lload(offset);
    cb.invokestatic(CD_OPS, "get", MT_GET);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    // B3-CODEGEN-CLOSURE: the fixed two-lane delivery rides one immutable
    // pair instead of a per-emission growable list.
    ctx.deliver(List.of(new Codegen.Val(readWord0(cb, m), null),
        new Codegen.Val(readRef0(cb, m), null)), k, m);
  }
}
