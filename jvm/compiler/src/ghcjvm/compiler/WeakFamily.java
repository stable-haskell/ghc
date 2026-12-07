// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code weak} family (Goal 0024): the five weak-pointer primops.
 *
 * <p>Shapes (pinned GHC 9.14 {@code primops.txt.pp}):
 * <ul>
 *   <li>{@code mkWeak#}: {@code k -> v -> finalizer -> State# -> (# State#, Weak# #)}
 *   <li>{@code mkWeakNoFinalizer#}: {@code k -> v -> State# -> (# State#, Weak# #)}
 *   <li>{@code addCFinalizerToWeak#}: {@code Addr# -> Addr# -> Int# -> Addr# -> Weak#
 *       -> State# -> (# State#, Int# #)} (1 on success, 0 if dead)
 *   <li>{@code deRefWeak#}: {@code Weak# -> State# -> (# State#, Int#, a #)}
 *   <li>{@code finalizeWeak#}: {@code Weak# -> State# -> (# State#, Int#, action #)}
 *       (the unboxed Maybe carries the finalization ACTION, never run here)
 * </ul>
 *
 * <p>All five are Codegen-owned handlers (never plain emitters): every RTS
 * entry can refuse with {@link Abi#FAULT}, and creation/attach ({@code mk#},
 * {@code mkNoFinalizer#}, {@code addC#}) can bounce with {@link Abi#YIELD}
 * past the registry trigger. The handler installs the result-shaped
 * completed-operation {@link ghcjvm.rts.WeakResume} frame into {@code f.next}
 * before a bouncing call (M1 owner duty: creation 0W/1R, attach 1W/0R),
 * pushes the return frame when non-tail, then dispatches the status:
 * {@code FAULT} and {@code YIELD} return immediately; {@code RETURN}
 * delivers the fiber registers ({@code r[0]} wrapper/value/action,
 * {@code w[0]} flag) into the continuation. The resume returns
 * {@code RETURN} (never enters): resuming re-executes nothing, and the
 * pending pass stays explicitly outstanding for the service follow-up.
 * No argument is checked by cast: the RTS kind gates refuse precisely
 * ({@code REFUSED}) while a {@code checkcast} would throw an uncaught
 * Java exception.
 *
 * <p>Below {@link ghcjvm.rts.Weak#TRIGGER_MIN} live entries creation always
 * returns; the post-bounce pass service and finalizer delivery stay
 * coordinator-owned follow-ups. A bounced creation/attach resumes normally
 * with the pass still pending (no loud failure, no replay). {@code Primops}
 * keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/weak.json}.
 */
public final class WeakFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "weak";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("mkWeak#", WeakFamily::emitMk);
    out.put("mkWeakNoFinalizer#", WeakFamily::emitMkNoFinalizer);
    out.put("addCFinalizerToWeak#", WeakFamily::emitAddC);
    out.put("deRefWeak#", WeakFamily::emitDeRef);
    out.put("finalizeWeak#", WeakFamily::emitFinalize);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_WEAK = ClassDesc.of("ghcjvm.rts.Weak");
  private static final ClassDesc CD_WEAK_RESUME = ClassDesc.of("ghcjvm.rts.WeakResume");
  private static final MethodTypeDesc MT_RESUME_FRAME =
      MethodTypeDesc.of(Codegen.CD_INFO);
  private static final MethodTypeDesc MT_MK = MethodTypeDesc.of(
      CD_int, Codegen.CD_FIBER, CD_Object, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_MK_NO_FINALIZER = MethodTypeDesc.of(
      CD_int, Codegen.CD_FIBER, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_ADD_C = MethodTypeDesc.of(
      CD_int, Codegen.CD_FIBER, CD_Object, CD_Object, CD_long, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_WEAK_FIBER_I = MethodTypeDesc.of(
      CD_int, Codegen.CD_FIBER, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: status dispatch (FAULT/YIELD) plus the M1 resume and
    // return-frame protocol cannot live in a plain emitter.
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, (cb, a, r) -> {
        throw new IllegalStateException("weak " + op + " must be emitted by Codegen");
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

  @Override
  public Set<String> controlEffects() {
    return NO_FX;
  }

  /**
   * B3 shared empty effect set: the effect query built a fresh empty set per
   * call; one static serves every call.
   */
  private static final Set<String> NO_FX = Set.of();

  /** B3 hoisted array descriptor: the word reader below allocated the carrier per emission. */
  private static final ClassDesc CD_LONG_ARR = CD_long.arrayType();

  /** B3 cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failWeakArity(String name, String expectation) {
    return new Codegen.Failure(name + " expects " + expectation);
  }

  /** B3 cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failWeakRef(String what) {
    return new Codegen.Failure(what + " expects a reference local");
  }

  /** B3 cold arm: State# refusal construction lives off the hot path. */
  private static Codegen.Failure failWeakState(String name) {
    return new Codegen.Failure(name + " expects a zero-width State# argument");
  }

  /*
   * Note [W194-05 Weak Handler Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The handlers below resolve JVM locals for their operands, so a null
   * carrier (op, continuation, method, or context) used to surface as
   * the JVM's own NullPointerException with no op attribution, and a
   * negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot value
   * was silently emitted into the classfile far from the offending
   * primop site. Every entry therefore pins the carrier first via
   * requireLower (a null carrier refuses with the attributed shape
   * text), then the exact arity, then the reference-lane checks, then
   * the u2 slot bounds in refArg, and only then the zero-width State#
   * pin. The lane checks stay before the State# pin so exact-arity
   * all-word probes keep reporting their lane witness first
   * (CompilerFamiliesAuditCheck pass-through legs). The M1 resume
   * install precedes the bouncing RTS call and the status dispatch
   * dominates delivery, so the creation/attach handshake can neither
   * strand the pending pass nor drop the fiber registers.
   */

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /** B3 cold arm: slot-bound refusal construction lives off the hot path. */
  private static Codegen.Failure failWeakSlot(String what, int slot) {
    return new Codegen.Failure(what + " slot index out of bounds: saw "
        + slot + ", want [0, 65535]");
  }

  /**
   * Carrier gate: a null handler carrier (op, continuation, method, or
   * context) is a malformed lowering, so it refuses with the op's own
   * attributed shape text instead of surfacing the JVM's own
   * NullPointerException. Returns the live argument list otherwise.
   */
  private static List<Arg> requireLower(String name, String expectation, OpE op,
      Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    if (op == null || k == null || m == null || ctx == null || op.args() == null) {
      throw failWeakArity(name, expectation);
    }
    return op.args();
  }

  /**
   * Zero-width {@code State#} pin at logical position {@code i} (the
   * ContinuationFamily/PromptTagFamily precedent): the position is erased,
   * so only the absence of a runtime local proves it. A live word or
   * reference value threaded into the position previously sailed past
   * every Codegen gate (the lane checks above never resolve it) and
   * emitted as if well-formed; now it refuses fail-closed. Runs after
   * the lane gates so exact-arity all-word probes still report their
   * lane witness first (CompilerFamiliesAuditCheck pass-through legs).
   */
  private static void requireState(OpE op, int i, Codegen.Method m, String name)
      throws Codegen.Failure {
    Arg s = op.args().get(i);
    if (!(s instanceof VarArg va) || m.locals.containsKey(va.id().key())
        || (va.id().isLocal() && !m.zeroWidth.contains(va.id().key()))) {
      throw failWeakState(name);
    }
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (!v.ref() || v.local() == null) {
      throw failWeakRef(what);
    }
    int slot = v.local().slot();
    if (slot < 0 || slot > MAX_LOCAL) {
      throw failWeakSlot(what, slot);
    }
    return slot;
  }

  /**
   * M1: install the result-shaped completed-operation resume before a
   * bouncing RTS call ({@code createFrame} for creation, {@code attachFrame}
   * for attach).
   */
  private static void installResume(CodeBuilder cb, String frame) {
    cb.aload(1);
    cb.invokestatic(CD_WEAK_RESUME, frame, MT_RESUME_FRAME);
    cb.putfield(Codegen.CD_FIBER, "next", Codegen.CD_INFO);
  }

  /**
   * Dispatch a bouncing RTS status on the stack: {@code FAULT} and
   * {@code YIELD} return immediately, {@code RETURN} falls through with the
   * status popped.
   */
  private static void dispatchYielding(CodeBuilder cb) {
    Label notFault = cb.newLabel();
    Label notYield = cb.newLabel();
    cb.dup();
    cb.ldc(Abi.FAULT);
    cb.if_icmpne(notFault);
    cb.ireturn();
    cb.labelBinding(notFault);
    cb.dup();
    cb.ldc(Abi.YIELD);
    cb.if_icmpne(notYield);
    cb.ireturn();
    cb.labelBinding(notYield);
    cb.pop();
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
   * {@code mkWeak#}: {@code k -> v -> finalizer -> State# -> Weak#}.
   * Bounces past the registry trigger; the wrapper arrives in {@code r[0]}.
   */
  private static void emitMk(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "mkWeak#";
    List<Arg> args = requireLower(name, "key, value, finalizer, and State# arguments",
        op, k, m, ctx);
    if (args.size() != 4) {
      throw failWeakArity(name, "key, value, finalizer, and State# arguments");
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 256);
    int key = refArg(ctx, args, 0, m, name + " key");
    int val = refArg(ctx, args, 1, m, name + " value");
    int fin = refArg(ctx, args, 2, m, name + " finalizer");
    requireState(op, 3, m, name);
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    installResume(cb, "createFrame");
    cb.aload(1);
    cb.aload(key);
    cb.aload(val);
    cb.aload(fin);
    cb.invokestatic(CD_WEAK, "mk", MT_MK);
    dispatchYielding(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null)), k, m);
  }

  /**
   * {@code mkWeakNoFinalizer#}: {@code k -> v -> State# -> Weak#}.
   * Same bounce protocol as {@code mkWeak#} via {@code mkNoFinalizer}.
   */
  private static void emitMkNoFinalizer(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "mkWeakNoFinalizer#";
    List<Arg> args = requireLower(name, "key, value, and State# arguments", op, k, m, ctx);
    if (args.size() != 3) {
      throw failWeakArity(name, "key, value, and State# arguments");
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 256);
    int key = refArg(ctx, args, 0, m, name + " key");
    int val = refArg(ctx, args, 1, m, name + " value");
    requireState(op, 2, m, name);
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    installResume(cb, "createFrame");
    cb.aload(1);
    cb.aload(key);
    cb.aload(val);
    cb.invokestatic(CD_WEAK, "mkNoFinalizer", MT_MK_NO_FINALIZER);
    dispatchYielding(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readRef0(cb, m), null)), k, m);
  }

  /**
   * {@code addCFinalizerToWeak#}: {@code Addr# -> Addr# -> Int# -> Addr# -> Weak#
   * -> State# -> Int#}. Flag 1 on success, 0 if dead; bounces like creation.
   */
  private static void emitAddC(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "addCFinalizerToWeak#";
    List<Arg> args = requireLower(name, "function, data, flag, env, weak, and State# arguments",
        op, k, m, ctx);
    if (args.size() != 6) {
      throw failWeakArity(name, "function, data, flag, env, weak, and State# arguments");
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 320);
    int fp = refArg(ctx, args, 0, m, name + " function");
    int ptr = refArg(ctx, args, 1, m, name + " data pointer");
    Codegen.Val flag = ctx.argVal(args.get(2), m);
    if (flag.ref()) {
      throw failWeakArity(name, "an Int# flag");
    }
    // The flag word slot is a u2 bound like every other resolved local:
    // it reads before the State# pin so corrupt flag slots report here,
    // never as the token witness.
    if (flag.local() != null
        && (flag.local().slot() < 0 || flag.local().slot() > MAX_LOCAL)) {
      throw failWeakSlot(name + " flag", flag.local().slot());
    }
    int env = refArg(ctx, args, 3, m, name + " env pointer");
    int weak = refArg(ctx, args, 4, m, name + " weak");
    requireState(op, 5, m, name);
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    installResume(cb, "attachFrame");
    cb.aload(1);
    cb.aload(fp);
    cb.aload(ptr);
    if (flag.local() != null) {
      cb.lload(flag.local().slot());
    } else {
      cb.ldc(flag.word());
    }
    cb.aload(env);
    cb.aload(weak);
    cb.invokestatic(CD_WEAK, "addC", MT_ADD_C);
    dispatchYielding(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readWord0(cb, m), null)), k, m);
  }

  /**
   * {@code deRefWeak#}: {@code Weak# -> State# -> (# Int#, a #)}.
   * Straight-line: flag plus value (or flag 0 plus DUMMY); never bounces.
   */
  private static void emitDeRef(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    emitWeakRead(op, k, m, ctx, "deRefWeak#", "deRef");
  }

  /**
   * {@code finalizeWeak#}: {@code Weak# -> State# -> (# Int#, action #)}.
   * Straight-line: the RTS freezes and reports the Haskell action
   * ({@code w[0]=1}) or flag 0 plus DUMMY; running it is the caller's duty.
   */
  private static void emitFinalize(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    emitWeakRead(op, k, m, ctx, "finalizeWeak#", "finalizeExplicit");
  }

  /**
   * B3 shared weak-read lowering: the two straight-line readers differ
   * only in the RTS entry called; status dispatch plus the flag/value
   * delivery are one shape.
   */
  private static void emitWeakRead(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx,
      String name, String entry) throws Codegen.Failure {
    List<Arg> args = requireLower(name, "a Weak# and State# arguments", op, k, m, ctx);
    if (args.size() != 2) {
      throw failWeakArity(name, "a Weak# and State# arguments");
    }
    // B3 Ctrl Families Perf (see Note [B3 Ctrl Families Perf] in
    // {@code ExceptionFamily}): the deferred budget check keeps the exact
    // refusal while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 192);
    int weak = refArg(ctx, args, 0, m, name + " weak");
    requireState(op, 1, m, name);
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(weak);
    cb.invokestatic(CD_WEAK, entry, MT_WEAK_FIBER_I);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    List<Codegen.Val> results = new ArrayList<>();
    results.add(new Codegen.Val(readWord0(cb, m), null));
    results.add(new Codegen.Val(readRef0(cb, m), null));
    ctx.deliver(results, k, m);
  }
}
