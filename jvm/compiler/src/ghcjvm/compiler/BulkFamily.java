// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code bulk} family (Goal 0024 B1, F-N1-narrow): bulk native-memory
 * fills over {@code ghcjvm.rts.Addr}.
 *
 * <p>ONE row now: {@code setAddrRange#} (T491, {@code SetAddrRangeOp}, pinned
 * {@code primops/vendor/primops.txt.pp}:2240-2253): {@code Addr# -> Int# ->
 * Int# -> State# RealWorld -> State# RealWorld}, Spec {@code (4,1,
 * [ADDR,INT,INT,VOID],[VOID])}, no poly, no control effect, parks false.
 * The emitter loads the destination reference plus the length and byte
 * words and invokes the frozen NATIVE-only entry {@code
 * ghcjvm/rts/Addr.setRange(JJ)V} (dst is the receiver; len&lt;0 refuses
 * with {@code IndexOutOfBoundsException}; token+len overflow-checked;
 * base must be in-span-or-end-exact even for len==0; fill byte is the
 * low 8 bits; FFM span faults surface as {@code IndexOutOfBoundsException};
 * no keepAlive fence). The RTS entry {@code ghcjvm/rts/Addr.setRange} is
 * live and integrated (see Note [W191-03 Bulk fill audit]); this slice
 * owns the compiler side only.
 *
 * <p>The receiver {@code checkcast} is the verifier-required narrowing:
 * Codegen passes ADDR-lane values as {@code Object} locals (the "Ref lanes
 * are Object" precedent, same as every {@code OffAddrFamily} emitter), so
 * the {@code invokevirtual} needs the {@code Addr} cast. Claims: {@code
 * primops/families/bulk.json}. {@code Primops} keeps the Spec shape
 * (coordinator wires at READY).
 *
 * <p>Family shape anticipates six future bulk rows (copy/fill siblings
 * under the owed F-N1-broad/F-O1/F-O2 contract); no future row is named,
 * claimed, or emitted here.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * hoisted descriptors, one shared lowering per row shape, cold builders
 * via {@code .concat(...)}.
 */
public final class BulkFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "bulk";
  }

  // B3 allocation hoist: see ArrayFamily.NO_HANDLERS (one static per empty
  // registry; the dispatch fill and S3 gates query these per instantiation).
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_SET_RANGE =
      MethodTypeDesc.of(CD_void, CD_long, CD_long);

  /**
   * B3 spec table: the bulk rows (today one) differ only in op name, RTS
   * entry, and descriptor, so one shared shape lowers every row (dst is
   * the Addr receiver, len and byte ride the long lanes). Each row also
   * declares its physical slot arity (State# is zero-width and elided),
   * so the {@code checked} guard below fails malformed slots closed.
   */
  private record BulkSpec(String op, String method, MethodTypeDesc desc,
      int wantArgs, int wantResults) {}

  private static final List<BulkSpec> BULK_SPECS = List.of(
      new BulkSpec("setAddrRange#", "setRange", MT_SET_RANGE, 3, 0));

  /*
   * Note [W191-03 Bulk fill audit]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Zero-length fills: Addr.setRange validates every range including
   * len == 0 (the base must be in-span-or-end-exact, so a past-end base
   * refuses even for an empty fill); no zero-length shortcut lives in the
   * emitter below or in the RTS entry, so the checking lane observes the
   * same refusal a one-byte fill would. Negative/out-of-bounds: len < 0
   * refuses, token < 0 or token > size refuses, and len > size - token
   * refuses (overflow-safe: token <= size is established first); the fill
   * byte is the low 8 bits of the word lane. Arity: the single
   * setAddrRange# row pins (3, 0) with its own op name in the refusal
   * (see the checked wrapper in buildEmitters below).
   */
  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [B3 Bulk Emitter Slot Arity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitter indexes the physical slot arrays directly (a[0..2] for
   * dst, len, byte), so a short array used to surface as the JVM's own
   * bounds refusal with no op attribution, while a long array was
   * silently admitted. Every row is therefore wrapped in checked(op,
   * wantArgs, wantResults) (the ArrayFamily precedent): an off-arity
   * array refuses closed with an IllegalArgumentException naming the op
   * and the saw/want shapes, and an exact-arity call delegates
   * unchanged. Valid arities emit byte-identical bodies.
   *
   * <p>See Note [W193-04 IndexChar Emitter Slot Guards] on {@link
   * IndexCharFamily}: the same null carrier/slots refusal and the
   * same slot-value gate (negative or past-limit slot values name
   * no allocated method local; JVMS max_locals is u2) apply here,
   * with the same precedence (null, arity, slot values, emit).
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "bulk ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "bulk ".concat(op).concat(
            " emitter physical slot arity: saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site.
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "bulk ".concat(op).concat(" emitter slot index out of bounds: ")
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

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "bulk ".concat(op).concat(" emitter body must not be null"));
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // setAddrRange#: Addr# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
    // (4, 1); dst is the Addr receiver, len and byte ride the long lanes.
    // B3 per-emission hoist: the entry name and descriptor are row facts
    // bound once here (captured finals), so the hot path below carries no
    // per-emission record dereference — only the guard plus slot loads
    // and the call.
    for (BulkSpec spec : BULK_SPECS) {
      String op = spec.op();
      String method = spec.method();
      MethodTypeDesc desc = spec.desc();
      int wantArgs = spec.wantArgs();
      int wantResults = spec.wantResults();
      out.put(op, checked(op, wantArgs, wantResults, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(a[1]);
        cb.lload(a[2]);
        cb.invokevirtual(CD_ADDR, method, desc);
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
