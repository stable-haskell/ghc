// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code threadobserve} family: {@code listThreads#} over {@link
 * ghcjvm.rts.ThreadObserveOps}. {@code Primops} keeps the {@code Spec} shape
 * once the coordinator registers it. Claims: {@code
 * primops/families/threadobserve.json}.
 */
public final class ThreadObserveFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "threadobserve";
  }

  /**
   * B3 shared registries: the empty handler/ownership/effect queries each
   * built a fresh immutable per call; one static each serves every call.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> NO_OWNED = Set.of();
  private static final Set<String> NO_FX = Set.of();

  private static final ClassDesc CD_OBSERVE_OPS = ClassDesc.of("ghcjvm.rts.ThreadObserveOps");
  private static final MethodTypeDesc MT_LIST_THREADS = MethodTypeDesc.ofDescriptor(
      "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/HsArray;");

  /*
   * Note [Wave 205 ThreadObserve Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The {@code listThreads#} row below had no guard at all: a short
   * result array surfaced as the JVM's own bounds refusal with no op
   * attribution, a null carrier or slot array as a raw
   * NullPointerException, and a negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) result slot was silently emitted into the classfile
   * far from the offending primop site. The row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the ArrayFamily precedent) with
   * precedence null, arity, slot values, emit: a null builder refuses with
   * the attributed null-builder diagnostic, a null slot array saws -1
   * (never 0, so it cannot alias a valid shape) and lands in the
   * attributed arity diagnostic, and a negative or past-limit slot value
   * refuses with the op-attributed slot diagnostic; an exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. The census itself stays inside {@code ThreadObserveOps}.
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so the hot entry
   * stays well under the 325 B C2 inline budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "threadobserve ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal builder (ArrayFamily parity): a null
   * {@code CodeBuilder} refuses with an attributed {@code
   * IllegalArgumentException} naming the op instead of escaping as a raw
   * {@code NullPointerException} inside the classfile API. Outlined so hot
   * entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "threadobserve ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. Previously a negative slot was silently
   * emitted. The upper method-frame bound stays the verifier's domain
   * (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "threadobserve ".concat(op).concat(" emitter slot index out of bounds: ")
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
   * unchanged otherwise. The (null, [], []) audit probe refuses closed
   * here (fail-closed parity with the ArrayFamily null-builder gate).
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(body,
        "threadobserve ".concat(op).concat(" emitter body must not be null"));
    return (cb, a, r) -> {
      if (cb == null) {
        throw refuseBuilder(op);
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

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // listThreads#: State# RealWorld -> (# State# RealWorld, Array# ThreadId# #)
    // (1, 2, [VOID], [VOID, UNLIFTED]). The state arg is zero-width (no
    // lane read); the running fiber is local slot 1 (myThreadId#
    // precedent); the RTS entry resolves the fiber's scheduler and returns
    // a fresh frozen HsArray of canonical ThreadId holders. Never parks,
    // never a control effect. Physical slots are (0, 1): the state lanes
    // take no slots and the single lifted result rides r[0].
    out.put("listThreads#", checked("listThreads#", 0, 1, (cb, a, r) -> {
      cb.aload(1);
      cb.invokestatic(CD_OBSERVE_OPS, "listThreads", MT_LIST_THREADS);
      cb.astore(r[0]);
    }));
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Map<String, Handler> handlers() {
    return EMPTY_HANDLERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_FX;
  }
}
