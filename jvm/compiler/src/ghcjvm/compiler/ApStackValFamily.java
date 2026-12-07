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

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, (cb, a, r) -> {
        throw new IllegalStateException("apstackval " + op + " must be emitted by Codegen");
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

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (!v.ref() || v.local() == null) {
      throw failApStackRef(what);
    }
    return v.local().slot();
  }

  /** Resolve a word-lane argument to its local, materializing constants. */
  private static int wordArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (v.local() != null) {
      if (v.ref()) {
        throw failApStackWord(what);
      }
      return v.local().slot();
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
    List<Arg> args = op.args();
    // B3-CODEGEN-CLOSURE: the deferred budget check keeps the exact refusal
    // while the hot path skips the eagerly rendered owner string.
    ctx.requireMethodCode(name, 256);
    if (args == null || args.size() != 2 || args.get(0) == null || args.get(1) == null) {
      throw failApStackArity(name);
    }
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
