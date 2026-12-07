// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_char;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code indexchar} memory family: {@code indexCharOffAddr#} reads one
 * unsigned byte into the {@code Char#} word lane. The index is a byte offset
 * (Char width 1 in GHC's AccessOps); no State# argument or scaling applies.
 * Claims: {@code primops/families/indexchar.json}.
 *
 * <p>The existing {@link ghcjvm.rts.Addr#readCharOff(long)} runtime path owns
 * the target-defined static-literal bounds and virtual NUL terminator rule.
 * Pure and native addresses remain refused there. This family only lowers
 * the supplied reference and word slots; the integration owner registers
 * its Spec shape in Primops.
 *
 * <p>B3 misc slice (See Note [B3 Misc Families Perf] on {@link
 * PrimopFamilySpi}): the descriptors and the row table stay {@code static
 * final}; the registries are static instances (no per-call {@code
 * Map.of}/{@code Set.of}); the row loop binds the method and descriptor
 * to captured finals (no per-emission record dereference); and the arity
 * guard is the shared cold builder so the hot entry stays well under the
 * C2 {@code FreqInlineSize} (325 B) budget.
 */
public final class IndexCharFamily implements PrimopFamilySpi {
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final MethodTypeDesc MT_READ_CHAR = MethodTypeDesc.of(CD_char, CD_long);

  /**
   * B3 spec table: the index-char rows (today one) share the single
   * reference-plus-offset read shape; the JVM char result is already
   * unsigned and widens into the Char# word lane.
   */
  private record CharReadSpec(String op, String method, MethodTypeDesc desc) {}

  private static final List<CharReadSpec> CHAR_READ_SPECS = List.of(
      new CharReadSpec("indexCharOffAddr#", "readCharOff", MT_READ_CHAR));

  // B3 misc static registries: the dispatch fill and S3 gates query these
  // per instantiation, so fresh per-call maps/sets would allocate with zero
  // information.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  /*
   * Note [W193-04 IndexChar Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The row emitter below indexes the physical slot arrays directly
   * (a[0..1], r[0]), so a short array used to surface as the JVM's own
   * bounds refusal with no op attribution. The shared SPI arity guard
   * already attributed off-arity shapes but still dereferenced a null
   * carrier/slots as a raw NullPointerException and silently emitted a
   * negative slot value into the classfile. The row is therefore wrapped
   * in the local checked(op, 2, 1) (the ArrayFamily precedent): a null
   * carrier/slots refuses with the attributed null diagnostic, an
   * off-arity array with an IllegalArgumentException naming the op and
   * the saw/want shapes, and a negative or past-limit (> 0xFFFF, JVMS
   * max_locals is u2) slot value with the op-attributed slot diagnostic.
   * An exact-arity, in-bounds call delegates unchanged; valid arities
   * emit byte-identical bodies. The emitter pins the exact RTS entry
   * (Addr.readCharOff), so the runtime refusal audit (negative and
   * overflowing offsets, out-of-span element indexes, pure/native
   * carriers) stays bound inside Addr.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "indexchar ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the family id and the {@code physical
   * slot arity} marker so the arity-refusal pins keep matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "indexchar ".concat(op).concat(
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
        "indexchar ".concat(op).concat(" emitter slot index out of bounds: ")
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
          "indexchar ".concat(op).concat(" emitter body must not be null"));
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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (CharReadSpec spec : CHAR_READ_SPECS) {
      // B3: bind the row facts to captured finals (no per-emission record
      // dereference); the local checked gate keeps the hot entry small.
      String op = spec.op();
      String method = spec.method();
      MethodTypeDesc desc = spec.desc();
      out.put(op, checked(op, 2, 1, (cb, a, r) -> {
        cb.aload(a[0]);
        cb.checkcast(CD_ADDR);
        cb.lload(a[1]);
        cb.invokevirtual(CD_ADDR, method, desc);
        // JVM char is already unsigned; widen into the Char# word lane.
        cb.i2l();
        cb.lstore(r[0]);
      }));
    }
    return Map.copyOf(out);
  }

  @Override
  public String id() {
    return "indexchar";
  }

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
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
