// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code noduplicate} family (SPEC-GEN S2b re-cut): the
 * {@code noDuplicate#} plain emitter (moved from
 * {@code Primops.registerNoDuplicateFamily}; the no-op body is the native
 * single-capability fast path). {@code Primops} keeps the {@code Spec}
 * shape. Claims: {@code primops/families/noduplicate.json}.
 *
 * <p>B3 prim-misc slice: the registries are static instances (no per-call
 * {@code Map.of}/{@code Set.of}); and the physical-slot arity refusal is
 * a shared cold builder so the hot entry stays well under the C2 {@code
 * FreqInlineSize} (325 B) budget.
 */
public final class NoDuplicateFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "noduplicate";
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
        "noduplicate " + op + " emitter physical slot arity: saw ("
            + args + "," + results + "), want (" + wantArgs + "," + wantResults + ")");
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity(op, a.length, r.length, wantArgs, wantResults);
      }
      body.emit(cb, a, r);
    };
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // noDuplicate#: State# s -> State# s — zero-width in and out, so the
    // ordinary lane ABI applies with an empty body (moved verbatim).
    out.put("noDuplicate#", checked("noDuplicate#", 0, 0, (cb, a, r) -> {
      // Zero-width in and out: the slot arrays are empty and there is
      // nothing to move. The barrier is the ordered application itself.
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
