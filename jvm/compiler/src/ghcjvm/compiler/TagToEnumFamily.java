// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code tagtoenum} family (TAGTOENUM-FIX TC-R1, post-S2b cut): the
 * {@code tagToEnum#} handler plus the refusing Spec emitter (moved from
 * {@code Primops.registerTagToEnumFamily}). {@code Primops} keeps the
 * {@code Spec} shape. Claims: {@code primops/families/tagtoenum.json}.
 *
 * <p>The handler is a {@link CodegenCtx} trampoline onto {@code Codegen}'s
 * lowering: the body keeps using Codegen-private table/allocate/owner
 * internals ({@code doc.tycons}/{@code doc.constructors}, {@code allocate}),
 * so the whole lowering sits behind the one context member — the
 * {@code dataToTagReturnBlock} precedent on {@link CodegenCtx}.
 */
public final class TagToEnumFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "tagtoenum";
  }

  /**
   * B3 shared empty effect set: the effect query built a fresh empty set per
   * call; one static serves every call. The arity refusal arm
   * ({@code failTagToEnumArity}) already sits off the hot path.
   */
  private static final Set<String> NO_FX = Set.of();

  /** B3 row table: the tag-to-enum rows (today one) share the handler shape. */
  private static final List<String> TAGTOENUM_ROWS = List.of("tagToEnum#");

  private static final Map<String, Handler> HANDLERS = buildHandlers();

  private static Map<String, Handler> buildHandlers() {
    Map<String, Handler> out = new LinkedHashMap<>();
    for (String row : TAGTOENUM_ROWS) {
      out.put(row, TagToEnumFamily::emitTagToEnum);
    }
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Handler> handlers() {
    return HANDLERS;
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("tagToEnum# primop must be emitted by Codegen");
    };

    // tagToEnum#: Int# -> a — Codegen-owned (resolve result_tycon,
    // bounds-check, jump-table, raise on out-of-range).
    out.put("tagToEnum#", codegenOwned);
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
  private static Codegen.Failure failTagToEnumArity() {
    return new Codegen.Failure("tagToEnum# expects a single Int# argument");
  }

  /** B3 cold arm: result-shape refusal construction lives off the hot path. */
  private static Codegen.Failure failTagToEnumResult() {
    return new Codegen.Failure("tagToEnum# refuses non-lifted result (want [LIFTED])");
  }

  /**
   * {@code tagToEnum# tag#} at the enumeration named by the op's {@code
   * result_tycon}: tag <i>t</i> denotes the constructor with JSTG {@code
   * tag == t+1}. The family gate pins the op name, the single-argument
   * arity, and the lifted result lane before delegating to {@code Codegen}'s
   * lowering (bounds-checked jump-table; out-of-range raises through the
   * {@code raise#} protocol), which owns the constructor-table resolution.
   */
  private static void emitTagToEnum(
      OpE op, Codegen.Cont k, Codegen.Method m, CodegenCtx ctx) throws Codegen.Failure {
    if (!op.op().name().equals("tagToEnum#") || op.args().size() != 1) {
      throw failTagToEnumArity();
    }
    if (!op.resultReps().equals(List.of(Rep.LIFTED))) {
      throw failTagToEnumResult();
    }
    ctx.emitTagToEnum(op, k, m);
  }
}
