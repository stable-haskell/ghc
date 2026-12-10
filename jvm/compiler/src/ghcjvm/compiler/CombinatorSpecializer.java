// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;

/**
 * w277-s2c: boxed/unboxed lane-kind algebra for direct worker clones.
 *
 * <p>A saturated (or partial-clone) {@code $direct}/{@code $unboxed}
 * worker exists at exactly one lane shape: each non-{@code Fiber}
 * parameter lane is either a word lane ({@code long}) or a boxed lane
 * ({@code Object}), decided by the corresponding binder {@link Jstg.Rep}.
 * HOF clones in units such as {@code binary}/{@code containers}
 * specialize the same combinator at both shapes (e.g. a word-getter
 * clone beside the generic boxed clone), so a site whose lane kinds
 * or lane count disagree with the expected reps names a worker shape
 * that was never emitted. {@link #lanesBroken} refuses those sites
 * fail closed; callers keep the legacy path, which is always correct.
 *
 * <p>Zero-width {@code VOID} reps occupy no lane and are skipped.
 * Float/double/address/vector reps have no direct lane at all, so any
 * site expecting one is broken by construction.
 */
public final class CombinatorSpecializer {
  private CombinatorSpecializer() {}

  /** The lane kind one direct-site parameter occupies. */
  public enum Lane { BOXED, WORD, UNSUPPORTED }

  /** The lane kind of one site parameter descriptor (null fails closed). */
  public static Lane laneOf(ClassDesc desc) {
    if (ConstantDescs.CD_long.equals(desc)) {
      return Lane.WORD;
    }
    if (ConstantDescs.CD_Object.equals(desc)) {
      return Lane.BOXED;
    }
    return Lane.UNSUPPORTED;
  }

  /**
   * The lane kind expected for one binder rep, or null for a
   * zero-width {@code VOID} rep (no lane). Sub-word and full-word
   * integer reps all ride the single {@code long} word lane; lifted
   * reps ride the boxed lane; everything else is unsupported.
   */
  public static Lane expectedLane(Jstg.Rep rep) {
    if (rep == null) {
      return Lane.UNSUPPORTED;
    }
    return switch (rep.kind()) {
      case LIFTED, UNLIFTED, BOXED -> Lane.BOXED;
      case INT, INT8, INT16, INT32, INT64, WORD, WORD8, WORD16, WORD32, WORD64 -> Lane.WORD;
      case VOID -> null;
      default -> Lane.UNSUPPORTED;
    };
  }

  /**
   * True when the site's non-{@code Fiber} lanes do not exactly match
   * the expected reps: different lane count (partial/oversaturated
   * clone), a word lane where a boxed lane belongs or vice versa, an
   * unsupported expected rep, or a malformed coordinate (null reps,
   * null type, no parameters, a null rep element).
   */
  public static boolean lanesBroken(List<Jstg.Rep> expectedReps, MethodTypeDesc invokeType) {
    if (expectedReps == null || invokeType == null) {
      return true;
    }
    List<ClassDesc> params = invokeType.parameterList();
    if (params.isEmpty()) {
      return true;
    }
    List<Lane> expected = new ArrayList<>(expectedReps.size());
    for (Jstg.Rep rep : expectedReps) {
      Lane lane = expectedLane(rep);
      if (lane == Lane.UNSUPPORTED) {
        return true;
      }
      if (lane != null) {
        expected.add(lane);
      }
    }
    if (expected.size() != params.size() - 1) {
      return true;
    }
    for (int i = 0; i < expected.size(); i++) {
      if (laneOf(params.get(i + 1)) != expected.get(i)) {
        return true;
      }
    }
    return false;
  }

  /**
   * w278-s3a: true when {@code strictness} (the per-argument {@code S}/
   * {@code L}/{@code A} tokens filed for a compiled callee, boot-archive
   * or {@code --ref-doc}) is malformed evidence for {@code arity}
   * arguments: wrong length, an unknown or null token. Null
   * strictness carries no evidence and is not broken.
   */
  public static boolean strictnessBroken(List<String> strictness, int arity) {
    if (strictness == null) {
      return false;
    }
    if (arity < 0 || strictness.size() != arity) {
      return true;
    }
    for (String tok : strictness) {
      if (!"S".equals(tok) && !"L".equals(tok) && !"A".equals(tok)) {
        return true;
      }
    }
    return false;
  }

  /**
   * w278-s3a: the cross-module known-callee site gate. True when a
   * direct site supplying {@code suppliedArity} arguments to a callee
   * whose compiled arity, binder reps, and strictness are known must
   * fail closed to the legacy register/{@code Pap} path: the supplied
   * arity does not exactly saturate the known arity (partial or
   * oversaturated application -- the generic {@code Closure.enter}
   * lane owns those), the filed strictness is malformed, or the site
   * lanes disagree with the known binder reps
   * ({@link #lanesBroken}). A null {@code expectedReps} carries
   * arity/strictness evidence only. {@code knownArity < 0} is the
   * conflict sentinel (two compiled documents disagreed about the
   * callee) and always refuses.
   */
  public static boolean knownSiteBroken(
      int suppliedArity, int knownArity, List<Jstg.Rep> expectedReps,
      List<String> strictness, MethodTypeDesc invokeType) {
    if (knownArity < 0 || strictnessBroken(strictness, knownArity)) {
      return true;
    }
    return !PapSpecializer.saturated(suppliedArity, knownArity)
        || (expectedReps != null && lanesBroken(expectedReps, invokeType));
  }
}
