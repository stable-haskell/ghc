// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.MethodTypeDesc;
import java.util.List;

/**
 * w276-s2c: partial-application arity specialization for closure imports.
 *
 * <p>Cross-module {@code $direct} sites minted by {@link ImportDirectLowering}
 * carry the supplied argument count as a static bootstrap argument and the
 * lane signature as the site type. For {@code containers-0.8} / {@code
 * bytestring} closure imports the callee module's {@code $direct} worker is
 * emitted for exactly its saturated lane shape, so a site whose supplied
 * arity disagrees with its non-{@code Fiber} lane count names a worker shape
 * that does not exist (a partial or oversaturated application seen through a
 * truncated descriptor): a broken direct descriptor. Such sites must fail
 * closed to the legacy register/{@code Pap} path, which materializes the
 * partial application correctly.
 *
 * <p>The tightening is scoped to those closure-import units. Every other
 * unit keeps {@link ImportDirectLowering}'s established leniency (arity is
 * not tied to the lane count; probe shapes pin wider arities), so shipped
 * bytecode for existing callers is unchanged.
 */
public final class PapSpecializer {
  private PapSpecializer() {}

  /** Supplied-versus-expected arity relation for one application. */
  public enum Relation { SATURATED, PARTIAL, OVERSATURATED, UNKNOWN }

  /** Classify {@code supplied} arguments against an expected arity ({@code <0} = unknown). */
  public static Relation classify(int supplied, int expected) {
    if (expected < 0 || supplied < 0) {
      return Relation.UNKNOWN;
    }
    if (supplied < expected) {
      return Relation.PARTIAL;
    }
    if (supplied > expected) {
      return Relation.OVERSATURATED;
    }
    return Relation.SATURATED;
  }

  /** True when {@code supplied} exactly saturates {@code expected}. */
  public static boolean saturated(int supplied, int expected) {
    return classify(supplied, expected) == Relation.SATURATED;
  }

  /**
   * True for the closure-import units whose {@code $direct} workers exist
   * only at their saturated lane shape ({@code containers-0.8} and the
   * {@code bytestring} family, bare or versioned spellings). Fail closed:
   * tightening an unrelated unit only redirects that call to the legacy
   * path, never vice versa.
   */
  public static boolean isClosureImportUnit(String unit) {
    return unit != null
        && (unit.equals("containers") || unit.startsWith("containers-")
            || unit.equals("bytestring") || unit.startsWith("bytestring-"));
  }

  /** True when {@code callee} is a closure-import binding (see Note above). */
  public static boolean isClosureImport(Jstg.Ident callee) {
    return callee != null && isClosureImportUnit(callee.unit());
  }

  /**
   * True when a direct site for {@code callee} with {@code suppliedArity}
   * and site type {@code invokeType} would be a broken descriptor: a
   * closure-import callee whose supplied arity differs from the site's
   * non-{@code Fiber} lane count (partial or oversaturated application),
   * or a malformed coordinate (negative arity, missing type, no lanes).
   * Non-closure imports are never broken by this check.
   */
  public static boolean directDescriptorBroken(
      Jstg.Ident callee, int suppliedArity, MethodTypeDesc invokeType) {
    if (suppliedArity < 0 || invokeType == null) {
      return true;
    }
    if (!isClosureImport(callee)) {
      return false;
    }
    List<java.lang.constant.ClassDesc> params = invokeType.parameterList();
    if (params.isEmpty()) {
      return true;
    }
    return !saturated(suppliedArity, params.size() - 1);
  }
}
