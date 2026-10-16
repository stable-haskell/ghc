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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT status dispatch cannot live in a plain emitter.
    for (String name : HANDLERS.keySet()) {
      final String op = name;
      out.put(op, (cb, a, r) -> {
        throw new IllegalStateException("heapclosure " + op + " must be emitted by Codegen");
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
    return Set.of();
  }

  /** Resolve a reference-lane argument to its local, failing closed otherwise. */
  private static int refArg(CodegenCtx ctx, List<Arg> args, int i, Codegen.Method m, String what)
      throws Codegen.Failure {
    Codegen.Val v = ctx.argVal(args.get(i), m);
    if (!v.ref() || v.local() == null) {
      throw new Codegen.Failure(what + " expects a reference local");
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

  /**
   * {@code closureSize#}: {@code a -> Int#}. Straight-line: the size arrives
   * in {@code w[0]}; never enters, never bounces.
   */
  private static void emitClosureSize(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "closureSize#";
    List<Arg> args = op.args();
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);
    if (args.size() != 1) {
      throw new Codegen.Failure(name + " expects one argument");
    }
    int closure = refArg(ctx, args, 0, m, name + " closure");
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
