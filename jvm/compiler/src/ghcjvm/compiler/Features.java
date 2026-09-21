// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.ArrayList;
import java.util.List;
import java.util.Set;

/**
 * JSTG v2 feature names (spec V2.4 / {@code schemas/jstg-v2.schema.json} enum).
 *
 * <p>One closed known set for the Java reader and admission. Unknown names in
 * {@code requires} are malformed documents (Reader refuses with {@code V2.4}).
 * Known-but-unsupported names are carried on {@link Jstg.Doc#requires()};
 * {@link Admission} refuses the bindings that need them (ADR 0012 §8).
 *
 * <p>The v1 adapter bundle policy in {@code patches/ghc/jstg/features.py}
 * ({@code SUPPORTED_FEATURES}) is a different format; it is not this set.
 */
public final class Features {
  private Features() {}

  /** Spec V2.4: every {@code requires} entry must be one of these. */
  public static final Set<String> KNOWN =
      Set.of("bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec");

  /**
   * Features this compiler implements. Empty until a later goal wires each
   * construct; a known name outside this set is per-binding admission refusal.
   */
  public static final Set<String> SUPPORTED = Set.of();

  /** Sorted known names for diagnostics (matches the schema enum order). */
  public static final List<String> KNOWN_LIST = List.of(
      "bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec");

  public static boolean isKnown(String feature) {
    return KNOWN.contains(feature);
  }

  public static boolean isSupported(String feature) {
    return SUPPORTED.contains(feature);
  }

  /**
   * Declared {@code requires} entries this compiler does not implement.
   * Callers must pass {@link Jstg.Doc#requires()} so FE-3 negotiation is live.
   */
  public static List<String> unsupportedDeclared(List<String> requires) {
    List<String> out = new ArrayList<>();
    for (String f : requires) {
      if (!SUPPORTED.contains(f)) {
        out.add(f);
      }
    }
    return List.copyOf(out);
  }
}
