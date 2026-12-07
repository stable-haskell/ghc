// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code prefetch} family (Goal 0024 Q-SCALAR-VEC prefetch arm): the 16
 * cache-hint primops {@code prefetchByteArray{N}#}, {@code
 * prefetchMutableByteArray{N}#}, {@code prefetchAddr{N}#}, {@code
 * prefetchValue{N}#} (N in 0..3) lower to pure erasure. Pinned semantics
 * (primops.txt.pp): on the PPC native backend prefetch*N is a no-op, and the
 * operations never change the answer to a pure computation; the only
 * specified effects are cache residency and timing, which stay outside
 * differential-conformance scope. {@code ReadWriteEffect} is an ordering
 * barrier, and the barrier is the ordered application itself (precedent:
 * {@code NoDuplicateFamily}; unread levpoly slot precedent: {@code
 * CcsFamily}; native-no-code precedent: {@code TouchFamily} minus the fence,
 * since no keep-alive is specified).
 *
 * <p>Every emitter below has an empty body: it never reads argument slots
 * (no ENTER, no bounds/null/pin checks, no RTS call), touches nothing on the
 * JVM operand stack, and delivers the zero-width state result exactly as
 * {@code noDuplicate#} does. Locality levels 0-3 lower identically. {@code
 * Primops} keeps the {@code Spec} shapes. Claims: {@code
 * primops/families/prefetch.json}.
 *
 * <p>B3 prim-misc slice: the sixteen erasure rows are a {@code static
 * final} name table lowered by one shared no-op body (zero per-emit
 * allocation); the registries are static instances (no per-call {@code
 * Map.of}/{@code Set.of}); and the physical-slot arity refusal is a
 * shared cold builder so every hot entry stays well under the C2 {@code
 * FreqInlineSize} (325 B) budget.
 */
public final class PrefetchFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "prefetch";
  }

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /*
   * Note [Wave 205 Prefetch Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The sixteen erasure rows below never touch their slots, so a null
   * carrier or slot array used to succeed silently (the empty body never
   * dereferences it) and an off-arity array was silently admitted, hiding
   * a malformed call site. Every row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the ArrayFamily precedent) with
   * precedence null, arity, slot values, emit: a null builder refuses with
   * the attributed null-builder diagnostic, a null slot array saws -1
   * (never 0, so it cannot alias the valid zero-result shape) and lands in
   * the attributed arity diagnostic, and a negative or past-limit
   * (> 0xFFFF, JVMS max_locals is u2) slot value refuses with the
   * op-attributed slot diagnostic; an exact-arity, in-bounds call
   * delegates unchanged (still a pure erasure). Valid arities emit
   * byte-identical bodies.
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "prefetch ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "prefetch ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of a silent admit far from the offending
   * primop site. Previously out-of-range slots were silently admitted
   * (the erasure body never reads them). The upper method-frame bound
   * stays the verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "prefetch ".concat(op).concat(" emitter slot index out of bounds: ")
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
        "prefetch ".concat(op).concat(" emitter body must not be null"));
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

  /** B3 erasure row table: {primop, wantArgs}; every row takes zero results. */
  private static final String[][] PREFETCH_ROWS = {
    // ByteArray# -> Int# -> State# s -> State# s: hint erased. The array
    // reference and the byte offset (any Int64, however out-of-bounds)
    // stay unread in their slots; nothing is dereferenced or checked.
    {"prefetchByteArray0#", "2"},
    {"prefetchByteArray1#", "2"},
    {"prefetchByteArray2#", "2"},
    {"prefetchByteArray3#", "2"},
    // MutableByteArray# s -> Int# -> State# s -> State# s: same erasure on
    // the same UNLIFTED carrier lane; frozen/mutable/pinned/aliased states
    // are all equally unread.
    {"prefetchMutableByteArray0#", "2"},
    {"prefetchMutableByteArray1#", "2"},
    {"prefetchMutableByteArray2#", "2"},
    {"prefetchMutableByteArray3#", "2"},
    // Addr# -> Int# -> State# s -> State# s: hint erased. The address token
    // (null, pure, static, or native) is never materialized, so no profile
    // can refuse and no offset can fault.
    {"prefetchAddr0#", "2"},
    {"prefetchAddr1#", "2"},
    {"prefetchAddr2#", "2"},
    {"prefetchAddr3#", "2"},
    // a -> State# s -> State# s: hint erased. The levpoly value (WHNF,
    // thunk, bottom, unlifted payload, or function closure) is never read
    // and never ENTERed, so evaluation is never forced; nonforcing by
    // construction exactly as the getCurrentCCS# dummy.
    {"prefetchValue0#", "1"},
    {"prefetchValue1#", "1"},
    {"prefetchValue2#", "1"},
    {"prefetchValue3#", "1"},
  };

  /** B3 shared erasure body: one instance serves all sixteen rows. */
  private static final Primops.Emitter ERASE = (cb, a, r) -> {};

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // B3: one shared erasure shape over the PREFETCH_ROWS table; exact
    // per-row arities kept (locality levels 0-3 lower identically).
    for (String[] row : PREFETCH_ROWS) {
      String name = row[0];
      int wantArgs = Integer.parseInt(row[1]);
      out.put(name, checked(name, wantArgs, 0, ERASE));
    }
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
