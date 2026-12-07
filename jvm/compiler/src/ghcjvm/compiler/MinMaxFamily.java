// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Double;
import static java.lang.constant.ConstantDescs.CD_double;
import static java.lang.constant.ConstantDescs.CD_float;

import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * The {@code minmax} family (Goal 0024 fp-exact slice): {@code Double#}
 * and {@code Float#} minimum/maximum. All four are pure single-block
 * emitters with no control effect and no park; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/minmax.json}
 * (governor hookup).
 *
 * <p>Min/max follow {@link Math#min}/{@link Math#max} exactly: a NaN
 * operand propagates to NaN (unlike IEEE 754-2019 minimum/maximum, which
 * ignore a lone NaN), and mixed zeros yield -0 for min and +0 for max,
 * matching Haskell {@code min}/{@code max} on every non-NaN row. The
 * vendor contract (primops.txt.pp) leaves the NaN-operand selection
 * explicitly unspecified, so NaN rows are predicates or
 * observation-only, never required bit patterns (frozen policy P1-P5 in
 * {@code FpExactSlice.hs}).
 *
 * <p>B3 prim-misc slice: the row table stays {@code static final}; the
 * registries are static instances (no per-call {@code Map.of}/{@code
 * Set.of}); and the physical-slot arity refusal is a shared cold builder
 * so every hot entry stays well under the C2 {@code FreqInlineSize}
 * (325 B) budget.
 */
public final class MinMaxFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "minmax";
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

  private static final MethodTypeDesc DD_D =
      MethodTypeDesc.of(CD_double, CD_double, CD_double);
  private static final MethodTypeDesc FF_F =
      MethodTypeDesc.of(CD_float, CD_float, CD_float);

  /** B3 row table: the four rows differ only in lane and RTS entry. */
  private enum MinMaxLane { DOUBLE, FLOAT }

  private record MinMaxRow(String name, MinMaxLane lane, String entry) {}

  private static final List<MinMaxRow> MINMAX_ROWS = List.of(
      new MinMaxRow("minDouble#", MinMaxLane.DOUBLE, "min"),
      new MinMaxRow("maxDouble#", MinMaxLane.DOUBLE, "max"),
      new MinMaxRow("minFloat#", MinMaxLane.FLOAT, "min"),
      new MinMaxRow("maxFloat#", MinMaxLane.FLOAT, "max"));

  /**
   * B3 cold arity-refusal builder shared by all four min/max lanes (no
   * per-name duplication). The {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "minmax " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Cold null-slot refusal: fail closed before any emission, with the op named. */
  private static IllegalArgumentException refuseNull(String op) {
    return new IllegalArgumentException(
        "minmax " + op + " emitter null slot: refusing null builder or slot array");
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
        "minmax " + op + " emitter slot index out of bounds: "
            + lane + " " + position
            + " saw " + slot + ", want [0, 65535]");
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
          "minmax " + op + " emitter body must not be null");
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNull(op);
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
    for (MinMaxRow row : MINMAX_ROWS) {
      out.put(row.name(), checked(row.name(), 2, 1, row.lane() == MinMaxLane.DOUBLE
          ? doubleMinMax(row.entry()) : floatMinMax(row.entry())));
    }
    return Map.copyOf(out);
  }

  private static Primops.Emitter doubleMinMax(String name) {
    return (cb, a, r) -> {
      cb.lload(a[0]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.lload(a[1]);
      cb.invokestatic(CD_Double, "longBitsToDouble", EmitterSupport.J_D);
      cb.invokestatic(EmitterSupport.CD_MATH, name, DD_D);
      cb.invokestatic(CD_Double, "doubleToRawLongBits", EmitterSupport.D_J);
      cb.lstore(r[0]);
    };
  }

  private static Primops.Emitter floatMinMax(String name) {
    return (cb, a, r) -> {
      EmitterSupport.loadFloat(cb, a[0]);
      EmitterSupport.loadFloat(cb, a[1]);
      cb.invokestatic(EmitterSupport.CD_MATH, name, FF_F);
      EmitterSupport.storeFloat(cb, r[0]);
    };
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
