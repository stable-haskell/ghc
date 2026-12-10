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
 * truncated descriptor): a broken direct descriptor. The same applies to a
 * saturated site whose lane kinds (word vs boxed, w277-s2c) or return lane
 * (boxed vs {@code UnboxedRet} carrier) disagree with the worker clone.
 * Such sites must fail closed to the legacy register/{@code Pap} path,
 * which materializes the partial application correctly.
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
   * only at their saturated lane shape ({@code containers-0.8}, the
   * {@code bytestring} family, and {@code binary} -- whose HOF
   * get/put combinators clone at boxed and word lane shapes alike;
   * bare or versioned spellings). Fail closed: tightening an
   * unrelated unit only redirects that call to the legacy path,
   * never vice versa.
   */
  public static boolean isClosureImportUnit(String unit) {
    return unit != null
        && (unit.equals("containers") || unit.startsWith("containers-")
            || unit.equals("bytestring") || unit.startsWith("bytestring-")
            || unit.equals("binary") || unit.startsWith("binary-"));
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

  /**
   * w277-s2c: {@link #directDescriptorBroken} plus the lane-kind
   * check against the expected binder reps (see
   * {@link CombinatorSpecializer#lanesBroken}): a saturated site
   * whose word lane sits where the worker's boxed lane belongs (or
   * vice versa), or whose lane count names a partial clone, is
   * broken even though its arity saturates the site type. A null
   * {@code expectedReps} carries no lane evidence and keeps the
   * arity-only verdict.
   */
  public static boolean directDescriptorBroken(
      Jstg.Ident callee, int suppliedArity, MethodTypeDesc invokeType,
      List<Jstg.Rep> expectedReps) {
    if (directDescriptorBroken(callee, suppliedArity, invokeType)) {
      return true;
    }
    return expectedReps != null
        && isClosureImport(callee)
        && CombinatorSpecializer.lanesBroken(expectedReps, invokeType);
  }

  /**
   * w277-s2c: true when the site's return lane disagrees with its
   * bootstrap kind for a closure-import callee: an {@code UnboxedRet}
   * carrier return through the boxed {@code $direct} bootstrap, or a
   * plain return through the unboxed bootstrap. Non-closure imports
   * keep {@link ImportDirectLowering}'s established leniency.
   */
  public static boolean returnLaneBroken(
      Jstg.Ident callee, MethodTypeDesc invokeType, boolean unboxed) {
    if (invokeType == null || !isClosureImport(callee)) {
      return false;
    }
    boolean carrier = ImportDirectLowering.isUnboxedCarrierDesc(invokeType.returnType());
    return unboxed ? !carrier : carrier;
  }
}
