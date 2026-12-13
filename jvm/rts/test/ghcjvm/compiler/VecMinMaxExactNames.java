// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.ArrayList;
import java.util.List;

/**
 * Pure name-set gate for the VecMinMaxExact Haskell checks.
 *
 * <p>Replaces the retired Java-compiler registration intake check
 * (compiler code deleted with {@code jvm/compiler/}): a name is
 * supported iff it is {@code min<suffix>#} or {@code max<suffix>#} for one
 * of the 30 committed shapes in {@link VecMinMaxExactCheck#SHAPES} (the 60
 * concrete vector min/max names, min then max per shape). No compiler
 * registration is consulted; the substantive gate remains the exact
 * row-by-row sweep of a real {@code PROGRAM.jar} against the oracle.
 */
final class VecMinMaxExactNames {
  private VecMinMaxExactNames() {}

  private static final List<String> ALL_NAMES = allNames();

  private static List<String> allNames() {
    List<String> names = new ArrayList<>(60);
    for (VecMinMaxExactCheck.Shape shape : VecMinMaxExactCheck.SHAPES) {
      names.add("min" + shape.suffix() + "#");
      names.add("max" + shape.suffix() + "#");
    }
    return List.copyOf(names);
  }

  /** All 60 concrete min/max names in fixture order. */
  static List<String> all() {
    return ALL_NAMES;
  }

  /** True iff {@code name} is one of the 60 committed min/max names. */
  static boolean supported(String name) {
    return name != null && ALL_NAMES.contains(name);
  }
}
