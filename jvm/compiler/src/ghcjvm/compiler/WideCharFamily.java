// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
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

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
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
