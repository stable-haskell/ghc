// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;
import java.util.function.BiConsumer;

/**
 * The {@code char} family (SPEC-GEN S2b, R2): {@code Char#} comparisons
 * (unsigned order per StgToCmm/Prim.hs) plus {@code ord#}. Emitters moved
 * from {@code Primops}; {@code Primops} keeps the {@code Spec} shapes.
 * Claims: {@code primops/families/char.json}.
 */
public final class CharFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "char";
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

  /*
   * Note [B3 Indexed Char Rows]
   *
   * <p>The six {@code Char#} relations differ only in the taken branch and
   * the signed/unsigned lane (equality is lane-free, so the signed shape
   * serves; order needs the unsigned lane per StgToCmm/Prim.hs), so one row
   * array drives all six registrations through the shared
   * {@link EmitterSupport#signedCompare}/{@link EmitterSupport#unsignedCompare}
   * shapes. The rows live in a plain array with an indexed loop: no
   * per-row call-site chain and no iterator allocation at class-init.
   * {@code ord#} stays a direct put (identity shape, not a relation).
   */
  private record CharRow(
      String name, boolean unsigned, BiConsumer<CodeBuilder, Label> branch) {}

  /** B3: row array (see Note [B3 Indexed Char Rows]). */
  private static final CharRow[] CHAR_ROWS = {
      new CharRow("eqChar#", false, CodeBuilder::ifeq),
      new CharRow("neChar#", false, CodeBuilder::ifne),
      new CharRow("ltChar#", true, CodeBuilder::iflt),
      new CharRow("leChar#", true, CodeBuilder::ifle),
      new CharRow("gtChar#", true, CodeBuilder::ifgt),
      new CharRow("geChar#", true, CodeBuilder::ifge)};

  /*
   * Note [W193-04 Char Emitter Slot Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly (ord# reads
   * a[0]/r[0]; the six relations read a[0..1]/r[0]), so a short array used
   * to surface as the JVM's own bounds refusal with no op attribution, a
   * null array as a raw NullPointerException, and a negative slot value
   * was silently emitted into the classfile far from the offending
   * primop site. Every row is therefore wrapped in checked(op, wantArgs,
   * wantResults) (the ArrayFamily precedent): a null carrier/slots
   * refuses with the attributed null diagnostic and an off-arity array
   * with an IllegalArgumentException naming the op and the saw/want
   * shapes, and a negative or past-limit (> 0xFFFF, JVMS max_locals is
   * u2) slot value refuses with the op-attributed slot diagnostic. An
   * exact-arity, in-bounds call delegates unchanged. Valid arities emit
   * byte-identical bodies. Codepoint value checks stay out of the
   * emitter (Char# is an unchecked word-lane code point: chr# does no
   * range check and order is unsigned per StgToCmm/Prim.hs); surrogate
   * and out-of-Unicode (> 0x10FFFF) inputs stay refused inside the RTS
   * predicates (CharPredTables answers false: no such character).
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "char ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "char ".concat(op).concat(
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
        "char ".concat(op).concat(" emitter slot index out of bounds: ")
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
          "char ".concat(op).concat(" emitter body must not be null"));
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
    Map<String, Primops.Emitter> out = new LinkedHashMap<>(16);
    out.put("ord#", checked("ord#", 1, 1, EmitterSupport.unary(cb -> {})));
    for (int i = 0; i < CHAR_ROWS.length; i++) {
      CharRow row = CHAR_ROWS[i];
      out.put(
          row.name(),
          checked(
              row.name(),
              2,
              1,
              row.unsigned()
                  ? EmitterSupport.unsignedCompare(row.branch())
                  : EmitterSupport.signedCompare(row.branch())));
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
