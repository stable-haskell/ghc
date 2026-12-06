// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Abi;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code tag} family (SPEC-GEN S2b follow-up, 7th family): the
 * {@code dataToTagSmall#}/{@code dataToTagLarge#} handler (moved from
 * {@code Codegen.emitDataToTag}; the return block stays
 * {@code Codegen}-private behind
 * {@code CodegenCtx.dataToTagReturnBlock}) plus the two refusing Spec
 * emitters (moved from {@code Primops.registerDataToTagFamily}).
 * {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/tag.json}.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared emitter per shape, cold builders via
 * {@code .concat(...)}.
 */
public final class TagFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "tag";
  }

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    Handler dataToTag = TagFamily::emitDataToTag;
    out.put("dataToTagSmall#", dataToTag);
    out.put("dataToTagLarge#", dataToTag);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  /**
   * B3 precomputed descriptors: the handler below built these per emission
   * (reserve, word/ref pushes, continuation push, reserve-failed on every
   * site). The call shapes are frozen by the fiber frame signatures, so
   * the constants are shared with zero behavior change.
   */
  private static final MethodTypeDesc MT_TAG_RESERVE =
      MethodTypeDesc.of(CD_boolean, CD_int, CD_int);
  private static final MethodTypeDesc MT_TAG_RESERVE_FAILED = MethodTypeDesc.of(CD_int);
  private static final MethodTypeDesc MT_TAG_PUSH_W = MethodTypeDesc.of(CD_void, CD_long);
  private static final MethodTypeDesc MT_TAG_PUSH_R = MethodTypeDesc.of(CD_void, CD_Object);
  private static final MethodTypeDesc MT_TAG_PUSH_CONT = MethodTypeDesc.of(CD_void, Codegen.CD_INFO);

  /**
   * B3 shared empty effect set: the effect query built a fresh empty set per
   * call; one static serves every call. The handler's cold refusal arms
   * ({@code failDataToTagArity}/{@code failDataToTagLane}) already sit off
   * the hot path.
   */
  private static final Set<String> NO_FX = Set.of();

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("dataToTag primop must be emitted by Codegen");
    };

    // dataToTagSmall#: a_levpoly -> Int# — Codegen-owned (ENTER + tag read).
    out.put("dataToTagSmall#", codegenOwned);

    // dataToTagLarge#: a_levpoly -> Int# — Codegen-owned (ENTER + tag read).
    out.put("dataToTagLarge#", codegenOwned);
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

  /** B3 cold arm: arity refusal construction lives off the hot path. */
  private static Codegen.Failure failDataToTagArity(String name) {
    return new Codegen.Failure(name.concat(" expects a single lifted argument"));
  }

  /** B3 cold arm: lane refusal construction lives off the hot path. */
  private static Codegen.Failure failDataToTagLane(String name) {
    return new Codegen.Failure(name.concat(" expects a reference-lane argument local"));
  }

  /**
   * {@code dataToTagSmall#} / {@code dataToTagLarge#}: evaluate the argument
   * with ENTER (native H3: each primop evaluates it, like {@code cgIdApp}),
   * then read the zero-indexed constructor tag in the return block. The JVM
   * target has no pointer tagging, so both names share this lowering (DTW5:
   * small differs from large only where the target supports pointer tagging
   * and the index does not fit). Already-evaluated constructors RETURN
   * through the same block: the dispatcher returns non-thunk ENTER targets
   * as-is.
   */
  private static void emitDataToTag(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    String name = op.op().name();
    if (op.args().size() != 1) {
      throw failDataToTagArity(name);
    }
    Codegen.Val target = ctx.argVal(op.args().get(0), m);
    if (!target.ref() || target.local() == null) {
      throw failDataToTagLane(name);
    }
    ClassLimits.requireMethodCode(ctx.ownerPretty(name), 256);
    List<Ident> saved = List.copyOf(ctx.freeCont(k, m));
    int returnLabel = ctx.dataToTagReturnBlock(name, k, saved, m);
    int[] savedLanes = ctx.laneCountsOfIdents(saved, m);
    CodeBuilder cb = m.cb;
    cb.aload(1);
    cb.ldc(savedLanes[0]);
    cb.ldc(savedLanes[1] + 1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserve", MT_TAG_RESERVE);
    Label ok = cb.newLabel();
    cb.ifne(ok);
    cb.aload(1);
    cb.invokevirtual(Codegen.CD_FIBER, "reserveFailed", MT_TAG_RESERVE_FAILED);
    cb.ireturn();
    cb.labelBinding(ok);
    for (Ident v : saved) {
      Codegen.Local l = m.local(v);
      if (!l.ref()) {
        cb.aload(1);
        cb.lload(l.slot());
        cb.invokevirtual(Codegen.CD_FIBER, "pushW", MT_TAG_PUSH_W);
      }
    }
    for (Ident v : saved) {
      Codegen.Local l = m.local(v);
      if (l.ref()) {
        cb.aload(1);
        cb.aload(l.slot());
        cb.invokevirtual(Codegen.CD_FIBER, "pushR", MT_TAG_PUSH_R);
      }
    }
    cb.aload(1);
    ctx.infoLoad(returnLabel).accept(cb);
    cb.invokevirtual(Codegen.CD_FIBER, "pushContinuation", MT_TAG_PUSH_CONT);
    cb.aload(1);
    cb.getfield(Codegen.CD_FIBER, "r", Codegen.CD_OBJECT_ARR);
    cb.ldc(0);
    ctx.load(target, cb);
    cb.aastore();
    cb.ldc(Abi.ENTER);
    cb.ireturn();
  }
}
