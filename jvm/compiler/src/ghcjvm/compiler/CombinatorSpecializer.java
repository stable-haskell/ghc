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
}
