// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * JSTG v2 feature names (spec V2.4 / {@code schemas/jstg-v2.schema.json} enum).
 *
 * <p>One closed known set for the Java reader and admission. Unknown names in
 * {@code requires} are malformed documents (Reader refuses with {@code V2.4}).
 * Known-but-unsupported names are carried on {@link Jstg.Doc#requires()};
 * {@link Admission} refuses the bindings that need them (ADR 0012 §8, FE-3).
 *
 * <p>The v1 adapter bundle policy in {@code patches/ghc/jstg/features.py}
 * ({@code SUPPORTED_FEATURES}) is a different format; it is not this set.
 *
 * <p>See Note [B3 Compiler Tail Fams Perf] (on {@link ArrayFamily}):
 * the FE-3 static-init refusals below are built with {@code .concat(...)}
 * (never {@code +}): zero {@code invokedynamic} string-concat.
 */
public final class Features {
  private Features() {}

  /** Spec V2.4: every {@code requires} entry must be one of these. */
  public static final Set<String> KNOWN =
      Set.of("bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec");

  /**
   * Closed set of features this compiler implements. A known name outside
   * this set is per-binding admission refusal via {@link
   * #unsupportedDeclared} and {@link Admission}'s {@code needFeature} path
   * (FE-3). Goal 0024 wires {@code vec} as opaque object references
   * (F-VEC-REF-001); static constructors with vector fields still refuse in
   * the linker, and prim/alg case over a vector scrutinee still refuses in
   * {@link Admission}.
   *
   * <p>H1 does not add {@code ffi}. One allowlisted foreign op is admitted in
   * {@link Admission}; {@code needFeature("ffi")} still refuses every other
   * foreign operation and every label literal.
   */
  public static final Set<String> SUPPORTED = Set.of("vec");

  /**
   * Construct class for every known-but-unsupported feature. Total over
   * {@code KNOWN \ SUPPORTED}; Admission and the harness assert coverage.
   */
  public static final Map<String, String> UNSUPPORTED_CONSTRUCT;

  static {
    Map<String, String> m = new LinkedHashMap<>();
    m.put("bignat", "number literal of type bignat");
    m.put("ffi", "foreign operation or label literal");
    m.put("prim-call", "primcall operation");
    m.put("profiling", "profiling cost-centre stack");
    m.put("rubbish", "rubbish literal");
    m.put("ticks", "tick expression or con ticks");
    UNSUPPORTED_CONSTRUCT = Map.copyOf(m);
    for (String f : KNOWN) {
      if (!SUPPORTED.contains(f) && !UNSUPPORTED_CONSTRUCT.containsKey(f)) {
        throw new ExceptionInInitializerError("FE-3: UNSUPPORTED_CONSTRUCT missing ".concat(f));
      }
    }
    for (String f : SUPPORTED) {
      if (!KNOWN.contains(f)) {
        throw new ExceptionInInitializerError("FE-3: SUPPORTED not subset of KNOWN: ".concat(f));
      }
      if (UNSUPPORTED_CONSTRUCT.containsKey(f)) {
        throw new ExceptionInInitializerError(
            "FE-3: SUPPORTED feature still in UNSUPPORTED_CONSTRUCT: ".concat(f));
      }
    }
  }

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
   * Callers must pass {@link Jstg.Doc#requires()} so FE-3 negotiation is live;
   * {@link Admission} must drive a per-binding decision from the result.
   */
  public static List<String> unsupportedDeclared(List<String> requires) {
    List<String> out = new ArrayList<>(requires.size());
    for (String f : requires) {
      if (!SUPPORTED.contains(f)) {
        out.add(f);
      }
    }
    return List.copyOf(out);
  }
}
