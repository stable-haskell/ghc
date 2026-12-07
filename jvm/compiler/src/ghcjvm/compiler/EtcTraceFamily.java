// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code etctrace} family (Goal 0024 Etc trace trio): {@code
 * traceEvent#}, {@code traceBinaryEvent#} and {@code traceMarker#}
 * (table 715-717, vendor {@code primops.txt.pp:4009-4034}).
 *
 * <p>Pinned shapes: {@code Addr# -> State# s -> State# s} for the string
 * pair, {@code Addr# -> Int# -> State# s -> State# s} for the binary
 * member; all three are {@code ReadWriteEffect} and {@code out_of_line}.
 * Each emitter is one out-of-line primcall to the {@link
 * ghcjvm.rts.TraceSink} RTS entry of the same shape ({@code traceEvent(Fiber,
 * Addr)}, {@code traceBinaryEvent(Fiber, Addr, long)}, {@code
 * traceMarker(Fiber, Addr)}), which returns void, so there is no value
 * to deliver. The fiber travels at local 1 by the block-method
 * convention (the {@code raise#} / {@code getMaskingState#} emitter
 * precedent); the {@code State#} positions are zero-width and take no
 * slots. The {@code checkcast} is the verifier-required narrowing from
 * the {@code Object} reference lane to the {@code Addr} carrier (the
 * {@code readWord8OffAddr#} precedent); it passes null through to the
 * RTS entry, which refuses it. Read-write ordering is the ordered
 * application itself (the {@code touch#} precedent); nothing parks,
 * nothing is control-effect, and nothing is codegen-owned. {@code
 * Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/etctrace.json}.
 *
 * <p>B3 prim-misc slice: the descriptors stay {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class EtcTraceFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "etctrace";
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

  private static final ClassDesc CD_TRACE_SINK = ClassDesc.of("ghcjvm.rts.TraceSink");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_EVENT =
      MethodTypeDesc.of(CD_void, EmitterSupport.CD_FIBER, CD_ADDR);
  private static final MethodTypeDesc MT_BINARY =
      MethodTypeDesc.of(CD_void, EmitterSupport.CD_FIBER, CD_ADDR, CD_long);

  /*
   * Note [Wave 205 EtcTrace Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * All three lanes below index the physical slot arrays directly, so a
   * short array used to surface as the JVM's own bounds refusal with no op
   * attribution, a null carrier or slot array as a raw
   * NullPointerException, and a negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) slot value was silently emitted into the classfile
   * far from the offending primop site. Every row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the ArrayFamily precedent) with
   * precedence null, arity, slot values, emit: a null builder refuses with
   * the attributed null-builder diagnostic, a null slot array saws -1
   * (never 0, so it cannot alias a valid shape) and lands in the
   * attributed arity diagnostic, and a negative or past-limit slot value
   * refuses with the op-attributed slot diagnostic; an exact-arity,
   * in-bounds call delegates unchanged. Valid arities emit byte-identical
   * bodies. Read-write ordering stays the ordered application itself.
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "etctrace ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "etctrace ".concat(op).concat(" emitter null CodeBuilder"));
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
        "etctrace ".concat(op).concat(" emitter slot index out of bounds: ")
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
        "etctrace ".concat(op).concat(" emitter body must not be null"));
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
    // traceEvent#: Addr# -> State# s -> State# s — the State# positions
    // are zero-width, so the slot arrays carry only the address
    // reference. One out-of-line primcall; the RTS entry returns void.
    out.put("traceEvent#", checked("traceEvent#", 1, 0, (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_TRACE_SINK, "traceEvent", MT_EVENT);
    }));
    // traceBinaryEvent#: Addr# -> Int# -> State# s -> State# s — the
    // address reference plus the word-lane length. One out-of-line
    // primcall; the RTS entry returns void.
    out.put("traceBinaryEvent#", checked("traceBinaryEvent#", 2, 0, (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokestatic(CD_TRACE_SINK, "traceBinaryEvent", MT_BINARY);
    }));
    // traceMarker#: Addr# -> State# s -> State# s — same shape as
    // traceEvent#, a different sink kind. One out-of-line primcall.
    out.put("traceMarker#", checked("traceMarker#", 1, 0, (cb, a, r) -> {
      cb.aload(1);
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.invokestatic(CD_TRACE_SINK, "traceMarker", MT_EVENT);
    }));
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
