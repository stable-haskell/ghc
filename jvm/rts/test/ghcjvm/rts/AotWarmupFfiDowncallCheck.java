// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * AotWarmup FFI training gate: {@code AotWarmupMain.trainFfiDowncall}
 * passes at unit scale and restores clean state.
 *
 * <p>Legs: (1) the training turn exists with its production shape (public
 * static {@code int(int)}, {@code FFI_WARMUP_ROUNDS >= 10000}); (2) a small
 * turn returns 1; (3) {@code RtsSwitchPoints.isSingleFiberUnbounded()} is
 * identical before and after the turn (the single-fiber speculation the
 * dispatcher turn checks must survive FFI training); (4) the downcall plan
 * cache ({@code MallocOps.DOWNCALL_PLANS}) is empty afterwards, so no
 * training-time native address leaks into later in-process use; (5) the
 * turn refuses non-positive rounds fail-closed ({@code
 * IllegalArgumentException}) and still leaves the cache empty.
 *
 * <p>No timing assertions, no network. The native legs need the exact JVM
 * argv {@code java --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.rts.AotWarmupFfiDowncallCheck} (the FFM downcall link refuses
 * without the access grant). Exits nonzero on any failure.
 */
public final class AotWarmupFfiDowncallCheck {
  private AotWarmupFfiDowncallCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  /** Unit-scale rounds: exercises every leg without C2-threshold timing. */
  private static final int UNIT_ROUNDS = 64;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) throws Exception {
    try {
      trainPresent();
      trainOne();
      singleFiberIntact();
      planCacheCleared();
      refusesNonPositive();
    } finally {
      MallocOps.clearForeignExports();
    }
    System.out.println(
        "AotWarmupFfiDowncallCheck: " + passed + " passed, " + FAILURES.size()
            + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  private static void trainPresent() throws Exception {
    Method train;
    Field rounds;
    try {
      train = AotWarmupMain.class.getDeclaredMethod("trainFfiDowncall", int.class);
      rounds = AotWarmupMain.class.getDeclaredField("FFI_WARMUP_ROUNDS");
    } catch (NoSuchMethodException | NoSuchFieldException e) {
      check("ffi-train-present", false, "absent (production API regressed): " + e);
      return;
    }
    check("ffi-train-present",
        Modifier.isStatic(train.getModifiers())
            && Modifier.isPublic(train.getModifiers())
            && train.getReturnType() == int.class
            && Modifier.isStatic(rounds.getModifiers())
            && rounds.getType() == int.class,
        "unexpected shape: " + train + " / " + rounds);
    rounds.setAccessible(true);
    int want = rounds.getInt(null);
    check("ffi-train-rounds", want >= 10000, "rounds=" + want);
  }

  private static void trainOne() {
    boolean singleBefore = RtsSwitchPoints.isSingleFiberUnbounded();
    int got = AotWarmupMain.trainFfiDowncall(UNIT_ROUNDS);
    check("ffi-train-one", got == 1, "got=" + got);
    check("ffi-train-one-fiber",
        RtsSwitchPoints.isSingleFiberUnbounded() == singleBefore,
        "speculation flipped");
  }

  private static void singleFiberIntact() {
    boolean singleBefore = RtsSwitchPoints.isSingleFiberUnbounded();
    int got = AotWarmupMain.trainFfiDowncall(UNIT_ROUNDS);
    boolean singleAfter = RtsSwitchPoints.isSingleFiberUnbounded();
    check("ffi-single-fiber-intact",
        got == 1 && singleAfter == singleBefore,
        "got=" + got + " before=" + singleBefore + " after=" + singleAfter);
  }

  private static int downcallPlanCount() throws Exception {
    Field plans = MallocOps.class.getDeclaredField("DOWNCALL_PLANS");
    plans.setAccessible(true);
    Object value = plans.get(null);
    if (value instanceof Map<?, ?> map) {
      return map.size();
    }
    throw new IllegalStateException("DOWNCALL_PLANS is not a map: " + value);
  }

  private static void planCacheCleared() throws Exception {
    int got = AotWarmupMain.trainFfiDowncall(UNIT_ROUNDS);
    int count = downcallPlanCount();
    check("ffi-plan-cache-cleared", got == 1 && count == 0,
        "got=" + got + " plans=" + count);
  }

  private static void refusesNonPositive() throws Exception {
    boolean zeroRefused = false;
    try {
      AotWarmupMain.trainFfiDowncall(0);
    } catch (IllegalArgumentException e) {
      zeroRefused = true;
    }
    boolean negRefused = false;
    try {
      AotWarmupMain.trainFfiDowncall(-5);
    } catch (IllegalArgumentException e) {
      negRefused = true;
    }
    int count = downcallPlanCount();
    check("ffi-refuses-nonpositive", zeroRefused && negRefused,
        "zero=" + zeroRefused + " neg=" + negRefused);
    check("ffi-refuses-cache-clean", count == 0, "plans=" + count);
  }
}
