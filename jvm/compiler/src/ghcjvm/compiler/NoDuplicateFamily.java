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
 */
public final class NoDuplicateFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "noduplicate";
  }

  @Override
  public Map<String, Handler> handlers() {
    return Map.of();
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // noDuplicate#: State# s -> State# s — zero-width in and out, so the
    // ordinary lane ABI applies with an empty body (moved verbatim).
    out.put("noDuplicate#", (cb, a, r) -> {
      // Zero-width in and out: the slot arrays are empty and there is
      // nothing to move. The barrier is the ordered application itself.
    });
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return Set.of();
  }

  @Override
  public Set<String> controlEffects() {
    return Set.of();
  }
}
