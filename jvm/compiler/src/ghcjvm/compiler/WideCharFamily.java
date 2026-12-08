// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * The {@code widechar} family (HELLO-WIDECHAR-RECUT, post-S2b): the {@code
 * readWideCharOffAddr#} plain emitter. {@code Primops} keeps the {@code Spec}
 * shape. Claims: {@code primops/families/widechar.json}.
 *
 * <p>Pure straight-line lowering with no park and no control effect, so the
 * ordinary emitter path applies (no Codegen-owned dispatch): the
 * reference-lane operand is the {@code Addr} object, the word lane the
 * element index, and the {@code Char#} result rides the word lane (no
 * separate Char lane yet, like {@code readWideCharArray#}). Native
 * addresses read little-endian and zero-extend; pure and static addresses
 * refuse inside {@code Addr.readWideCharOff} (target-defined).
 */
public final class WideCharFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "widechar";
  }

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  /** HELLO-WIDECHAR: the {@code Addr} carrier for OffAddr emitters. */
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_ADDR_READ_WIDECHAR =
      MethodTypeDesc.of(CD_long, CD_long);

  /**
   * B3 prim-misc slice: the row table stays {@code static final}; the
   * registries are static instances (no per-call {@code Map.of}/{@code
   * Set.of}); and the physical-slot arity refusal is a shared cold builder
   * so the hot entry stays well under the C2 {@code FreqInlineSize}
   * (325 B) budget.
   */

  // B3 prim-misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /**
   * B3 cold arity-refusal builder. The {@code checked} guard keeps only the
   * length tests plus the throw on the hot path; the message concat and the
   * {@code IllegalArgumentException} construction live here so the hot
   * entry stays well under the 325 B C2 inline budget. Previously a short
   * slot array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "widechar " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own {@code NullPointerException} with no
   * op attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching; valid
   * arities emit byte-identical code (the check lives in the host-side
   * guard, never in the stub, keeping the zero-branch shape pin).
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "widechar " + op + " emitter physical slot arity: saw null carrier or slots, want ("
            + wantArgs + "," + wantResults + ")");
  }

  /*
   * Note [W207-01 WideChar Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitter below indexes the physical slot arrays directly (a[0..1],
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a negative slot value was silently
   * emitted into the classfile far from the offending primop site, and a
   * long array was silently admitted. The row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the AddrPointerAtomicFamily
   * precedent) with precedence null slots, arity, slot values,
   * null builder, emit: a null slot array refuses with the attributed
   * null diagnostic, an off-arity array with an IllegalArgumentException
   * naming the op and the saw/want shapes (the w189 oracle pins the
   * null-builder empty-shape probe to this arity diagnostic, so the
   * builder check stays last), and a negative or past-limit (> 0xFFFF,
   * JVMS max_locals is u2) slot value with the op-attributed slot
   * diagnostic; an exact-arity, in-bounds call delegates unchanged.
   * Valid arities emit byte-identical bodies. The (null, [], []) audit
   * probe refuses fail-closed here like every other hardened family.
   * Offset/value checks stay inside Addr (negative/overflowing offsets,
   * out-of-span element indexes, pure/native carriers).
   */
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
        "widechar " + op + " emitter slot index out of bounds: "
            + lane + " " + position + " saw " + slot + ", want [0, 65535]");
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

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /** Null/arity/slot-index guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "widechar op must not be null");
    Objects.requireNonNull(body, "widechar " + op + " emitter body must not be null");
    return (cb, a, r) -> {
      if (a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, slotCount(a), slotCount(r), wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      // The null-builder check stays last (the w189 oracle pins
      // `(null, [], [])` to the arity diagnostic): every malformed shape
      // still refuses with the op-attributed IllegalArgumentException.
      if (cb == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  /**
   * B3 spec table: the wide-char rows (today one) share the single
   * reference-plus-index read shape into the Char# word lane.
   */
  private record WideCharReadSpec(String op, String method, MethodTypeDesc desc) {}

  private static final List<WideCharReadSpec> WIDECHAR_SPECS = List.of(
      new WideCharReadSpec("readWideCharOffAddr#", "readWideCharOff", MT_ADDR_READ_WIDECHAR));

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // readWideCharOffAddr#: Addr# -> Int# -> State# s -> (# State# s, Char# #)
    // (saturated shape (3, 2); the State# positions are zero-width and elided
    // from the slot arrays).
    for (WideCharReadSpec spec : WIDECHAR_SPECS) {
      out.put(spec.op(), checked(spec.op(), 2, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(a[1]);
        cb.invokevirtual(CD_ADDR, spec.method(), spec.desc());
        cb.lstore(r[0]);
      }));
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
