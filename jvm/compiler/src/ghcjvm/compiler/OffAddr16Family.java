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

/** Emitters for the 16-bit OffAddr operations and their byte-offset aliases. */
public final class OffAddr16Family implements PrimopFamilySpi {
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_READ = MethodTypeDesc.of(CD_long, CD_long);
  private static final MethodTypeDesc MT_WRITE = MethodTypeDesc.of(CD_void, CD_long, CD_long);

  /*
   * Note [W205-01 OffAddr16 Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (a[0..2],
   * r[0]), so a short array used to surface as the JVM's own bounds
   * refusal with no op attribution, a null carrier or slot array as a raw
   * NullPointerException, a negative slot value was silently emitted into
   * the classfile far from the offending primop site, and a long array
   * was silently admitted. Every row is therefore wrapped in
   * checked(op, wantArgs, wantResults) (the OffAddrAtomicFamily
   * precedent) with precedence null, arity, slot values, emit: a null
   * builder, carrier, or slot array refuses with the attributed null
   * diagnostic, an off-arity array with an IllegalArgumentException
   * naming the op and the saw/want shapes, and a negative or past-limit
   * (> 0xFFFF, JVMS max_locals is u2) slot value with the op-attributed
   * slot diagnostic; an exact-arity, in-bounds call delegates unchanged.
   * Valid arities emit byte-identical bodies. Lane ownership/profile
   * refusals stay inside the {@code Addr} entries (each row pins its
   * exact entry target so the audit stays bound). The (null, [], [])
   * audit probe refuses with the attributed arity diagnostic, never a raw
   * NullPointerException or a silent admit.
   *
   * B3 cold builders: the {@code checked} guard keeps only the tests plus
   * the throws on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddr16 " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /**
   * B3 cold null-slot refusal: a null builder, carrier, or slot array is a
   * malformed emitter invocation, so it refuses with the attributed family
   * text instead of surfacing the JVM's own NullPointerException with no
   * op attribution. The message keeps the family id and the {@code
   * physical slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "offaddr16 ".concat(op).concat(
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
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "offaddr16 ".concat(op).concat(" emitter slot index out of bounds: ")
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

  /** Null/arity/slot-index guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "offaddr16 emitter op must not be null");
    Objects.requireNonNull(body, "offaddr16 ".concat(op).concat(" emitter body must not be null"));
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

  /** Shared 16-bit element/byte-offset load: one helper plus the lane mask. */
  private static Primops.Emitter read16(String helper, boolean unsigned) {
    return checked("read16:" + helper + (unsigned ? ":u" : ":s"), 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.invokevirtual(CD_ADDR, helper, MT_READ);
      if (unsigned) {
        cb.ldc(0xffffL);
        cb.land();
      }
      cb.lstore(r[0]);
    });
  }

  /** Shared 16-bit element/byte-offset store (narrowed {@code i2s}/{@code i2l}). */
  private static Primops.Emitter write16(String helper) {
    return checked("write16:" + helper, 3, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.l2i();
      cb.i2s();
      cb.i2l();
      cb.invokevirtual(CD_ADDR, helper, MT_WRITE);
    });
  }

  // B3 fused twins (see Note [B3 Mem Families Perf] in {@code
  // OffAddrFamily}): the 12 rows below collapse to 6 shared checked
  // instances. Read/index twins (F-P1 same load) share one instance, as
  // do the two same-helper writes; emission is byte-identical to the
  // pre-slice per-row closures.
  private static final Primops.Emitter READ16_ELEM = read16("readInt16Off", false);
  private static final Primops.Emitter READ16U_ELEM = read16("readInt16Off", true);
  private static final Primops.Emitter WRITE16_ELEM = write16("writeInt16Off");
  private static final Primops.Emitter READ16_AT = read16("readInt16OffAt", false);
  private static final Primops.Emitter READ16U_AT = read16("readInt16OffAt", true);
  private static final Primops.Emitter WRITE16_AT = write16("writeInt16OffAt");

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  @Override
  public String id() {
    return "offaddr16";
  }

  /**
   * B3 hoisted empty registries: the no-handler / no-owned / no-effect
   * answers are single shared instances, so repeated registry queries
   * allocate nothing per call.
   */
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_NAMES = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_NAMES;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_NAMES;
  }

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    out.put("readInt16OffAddr#", READ16_ELEM);
    out.put("readWord16OffAddr#", READ16U_ELEM);
    out.put("writeInt16OffAddr#", WRITE16_ELEM);
    out.put("writeWord16OffAddr#", WRITE16_ELEM);
    out.put("indexInt16OffAddr#", READ16_ELEM);
    out.put("indexWord16OffAddr#", READ16U_ELEM);

    out.put("readWord8OffAddrAsInt16#", READ16_AT);
    out.put("readWord8OffAddrAsWord16#", READ16U_AT);
    out.put("writeWord8OffAddrAsInt16#", WRITE16_AT);
    out.put("writeWord8OffAddrAsWord16#", WRITE16_AT);
    out.put("indexWord8OffAddrAsInt16#", READ16_AT);
    out.put("indexWord8OffAddrAsWord16#", READ16U_AT);
    return Map.copyOf(out);
  }
}
