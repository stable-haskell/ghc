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
 * The {@code wherefrom} family (Goal 0028): {@code whereFrom#} over the
 * constructor domain.
 *
 * <p>Pinned shape (pinned {@code primops/vendor/primops.txt.pp} row 714,
 * {@code WhereFromOp}, {@code GenPrimOp}, {@code NoEffect}): {@code a ->
 * Addr# -> State# s -> (# State# s, Int# #)} — fills the buffer with the
 * {@code InfoProvEnt} for the info table of the given object, {@code 1#} on
 * success, {@code 0#} otherwise. Physical: 2 REF args plus VOID; result 1
 * word.
 *
 * <p>Chosen lowering: the {@code deRefWeak#} straight-line HANDLER precedent
 * (no bounce, no park, no resume frame). {@code whereFrom#} is
 * Codegen-owned because the RTS entry can refuse with {@link Abi#FAULT},
 * and fault dispatch cannot live in a plain emitter. The handler resolves
 * the two reference-lane locals (closure, out buffer), pushes the return
 * frame when non-tail, calls {@code ghcjvm.rts.WhereFromOps.whereFrom},
 * dispatches {@code FAULT} (return immediately) versus {@code RETURN}
 * (deliver {@code w[0]} into the continuation). The RTS entry never yields,
 * never parks, and never enters the closure (current-info-pointer
 * inspection only), so no {@code YIELD} arm, no {@code f.next} install, and
 * no fuel tick is emitted. The pinned {@code (Fiber, Object, Addr)} RTS
 * signature forces one {@code checkcast} on the out lane (the {@code
 * AddrAddFamily} precedent for typed Addr callees); null flows through the
 * cast into the RTS {@code REFUSED} fault, and a non-Addr reference is
 * unreachable from Admission-checked JSTG, whose ADDR lane is enforced.
 *
 * <p>Exact Spec row for the integrator to register in {@code Primops} (NOT
 * registered by this slice — coordinator-owned):
 *
 * <pre>
 *   SPECS.put("whereFrom#", new Spec(3, 2,
 *       List.of(Rep.LIFTED, Rep.ADDR, Rep.VOID),
 *       List.of(Rep.VOID, Rep.INT),
 *       need(e, "whereFrom#")));
 * </pre>
 *
 * <p>with NO {@code argRepPoly} arm (bare {@code a} is lifted-kind per
 * genprimopcode alphaTyVarSpec/liftedTypeKind, not lev-poly; the old A1
 * bare-var rule is explicitly not copied into new rows), {@code
 * resultRepPoly} default false (concrete {@code VOID}/{@code INT}), and
 * no {@code isControlEffect} arm ({@code NoEffect}; fault dispatch is
 * not a control effect — the {@code deRefWeak#} precedent). The plain
 * emitter below throws (Codegen-owned), mirroring {@code WeakFamily}.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code keySet}/{@code
 * Set.of}); and the refusing emitter keeps its exact {@code
 * IllegalStateException} contract (FAULT dispatch cannot live in a
 * plain emitter).
 */
public final class WhereFromFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "wherefrom";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    out.put("whereFrom#", WhereFromFamily::emitWhereFrom);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.WhereFromOps");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_WHERE_FROM =
      MethodTypeDesc.of(CD_int, Codegen.CD_FIBER, CD_Object, CD_ADDR);

  // B3 prim-misc static registries: the S3 gates query these per
  // instantiation, so fresh per-call sets would allocate with zero
  // information.
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();
  private static final Set<String> CODEGEN_OWNED = HANDLERS.keySet();

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Codegen-owned: FAULT dispatch plus the return-frame protocol cannot
    // live in a plain emitter (the WeakFamily precedent).
    out.put("whereFrom#", (cb, a, r) -> {
      throw new IllegalStateException("wherefrom whereFrom# must be emitted by Codegen");
    });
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
   * {@code whereFrom#}: {@code a -> Addr# -> State# s -> (# State# s, Int#
   * #)}. Straight-line: the hit/miss flag arrives in {@code w[0]}; never
   * bounces, never parks.
   */
  private static void emitWhereFrom(OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx)
      throws Codegen.Failure {
    String name = "whereFrom#";
    List<Arg> args = op.args();
    if (args.size() != 3) {
      throw new Codegen.Failure(name + " expects a value, an out buffer, and State# arguments");
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 192);
    int closure = refArg(ctx, args, 0, m, name + " closure");
    int out = refArg(ctx, args, 1, m, name + " out buffer");
    boolean nonTail = !(k instanceof Codegen.Tail);
    ctx.pushReturnFrameIfNeeded(k, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.aload(closure);
    cb.aload(out);
    cb.checkcast(CD_ADDR);
    cb.invokestatic(CD_OPS, "whereFrom", MT_WHERE_FROM);
    dispatchSimple(cb);
    if (nonTail) {
      cb.ldc(Abi.RETURN);
      cb.ireturn();
      return;
    }
    ctx.deliver(List.of(new Codegen.Val(readWord0(cb, m), null)), k, m);
  }
}
