// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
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

  /**
   * B3 cold arity-refusal builder shared by the tagtoenum lane (the
   * TagFamily precedent): the {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so the hot entry stays
   * well under the C2 {@code FreqInlineSize} (325 B) budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "tagtoenum ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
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
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "tagtoenum ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. The audit probe ({@code null}, {@code []}, {@code
   * []}) passes through to the Codegen-owned body expecting the owner
   * {@code IllegalStateException} (the TagFamily parity: {@code
   * CompilerFamiliesAuditCheck.registries()} drives every Codegen-owned
   * refusing emitter with exactly that shape); every other malformed shape
   * refuses with the attributed diagnostic below.
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        () -> "tagtoenum ".concat(op).concat(" emitter body must not be null"));
    return (cb, a, r) -> {
      if (cb == null && a != null && r != null && a.length == 0 && r.length == 0) {
        body.emit(cb, a, r);
        return;
      }
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [W208 TagToEnum Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The refusing emitter below used to be a bare Codegen-owned lambda, so
   * an off-arity shape surfaced only the bare Codegen-owned refusal with
   * no op-attributed shape signal, a null slot array as a raw
   * NullPointerException, and a negative slot value would have been
   * silently admitted by any future non-refusing body. It is now wrapped
   * in checked("tagToEnum#", 1, 1) (the TagFamily precedent): the pins are
   * Spec(1, 1) with [INT] -> [LIFTED] (one arg slot, one result slot); the
   * exact (null, [], []) audit probe still passes through to the owner
   * IllegalStateException while every other malformed shape refuses with
   * the op-attributed diagnostic. Valid flows never reach this emitter
   * (Codegen-owned dispatch goes to the handler), so valid emission is
   * byte-identical.
   */
  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter codegenOwned = (cb, a, r) -> {
      throw new IllegalStateException("tagToEnum# primop must be emitted by Codegen");
    };

    // tagToEnum#: Int# -> a — Codegen-owned (resolve result_tycon,
    // bounds-check, jump-table, raise on out-of-range).
    out.put("tagToEnum#", checked("tagToEnum#", 1, 1, codegenOwned));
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
