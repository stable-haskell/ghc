// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;

/**
 * Compile-time throughput audit for the {@code perf-compiler-codegen-driver}
 * P0 slice: the shape-descriptor caches and the single-pass census /
 * override-grouping in {@link Codegen}, plus the streaming extraction and
 * single-walk validation in {@link AssembleExecutable}.
 *
 * <p>Every leg is load-independent (instance identity, descriptor
 * equality, refusal contracts) so the check is deterministic on a shared
 * host; wall-clock throughput is measured by the Python triad on real
 * multi-module JSTG inputs. See Note [Codegen Compile-Time Shape Caches]
 * in {@link Codegen} and Note [Assembly Throughput] in {@link
 * AssembleExecutable} for the enforced contracts.
 *
 * <p>Failing-first: against pre-change {@code Codegen} classes the cache
 * identity legs fail (every call builds a fresh descriptor) and the
 * reflected constant legs fail (the hoisted fields do not exist), while the
 * refusal legs still pass.
 */
public final class CodegenSpeedCheck {
  private CodegenSpeedCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
    } else {
      System.out.println("PASS " + name);
    }
  }

  /** Scalar shapes with a {@code Code.runDirect*} override (mirrors {@code RUN_DIRECT_SHAPES}). */
  private static final int[][] SHAPES = {
    {0, 0}, {1, 0}, {2, 0}, {3, 0}, {0, 1}, {0, 2}, {0, 3}, {1, 1}, {2, 1}, {1, 2},
  };

  private static MethodTypeDesc freshDirectMt(int words, int refs) {
    ClassDesc[] params = new ClassDesc[1 + words + refs];
    params[0] = ClassDesc.of("ghcjvm.rts.Fiber");
    for (int i = 0; i < words; i++) {
      params[1 + i] = ConstantDescs.CD_long;
    }
    for (int i = 0; i < refs; i++) {
      params[1 + words + i] = ConstantDescs.CD_Object;
    }
    return MethodTypeDesc.of(ConstantDescs.CD_int, params);
  }

  private static void cacheIdentity() {
    for (int[] shape : SHAPES) {
      int words = shape[0];
      int refs = shape[1];
      MethodTypeDesc first = Codegen.invokeDirectMt(words, refs);
      MethodTypeDesc second = Codegen.invokeDirectMt(words, refs);
      check("directMt(" + words + "," + refs + ") memoized", first == second);
      check("directMt(" + words + "," + refs + ") byte-identical",
          first.equals(freshDirectMt(words, refs))
              && first.descriptorString().equals(freshDirectMt(words, refs).descriptorString()));
    }
  }

  private static void hoistedConstants() {
    try {
      ClassDesc unboxedRet =
          (ClassDesc) Codegen.class.getDeclaredField("CD_UNBOXED_RET").get(null);
      check("CD_UNBOXED_RET hoisted",
          unboxedRet.equals(ClassDesc.of("ghcjvm.rts.UnboxedRet")));
    } catch (ReflectiveOperationException e) {
      check("CD_UNBOXED_RET hoisted: " + e, false);
    }
    try {
      MethodTypeDesc bounce =
          (MethodTypeDesc) Codegen.class.getDeclaredField("MT_UNBOXED_BOUNCE").get(null);
      check("MT_UNBOXED_BOUNCE hoisted",
          bounce.equals(MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.UnboxedRet"),
              ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_int)));
    } catch (ReflectiveOperationException e) {
      check("MT_UNBOXED_BOUNCE hoisted: " + e, false);
    }
  }

  private static void concurrentIdentity() {
    ExecutorService pool = Executors.newFixedThreadPool(8);
    try {
      List<Callable<Boolean>> tasks = new ArrayList<>();
      for (int t = 0; t < 8; t++) {
        tasks.add(() -> {
          for (int round = 0; round < 50; round++) {
            for (int[] shape : SHAPES) {
              MethodTypeDesc a = Codegen.invokeDirectMt(shape[0], shape[1]);
              MethodTypeDesc b = Codegen.invokeDirectMt(shape[0], shape[1]);
              if (a != b || !a.equals(freshDirectMt(shape[0], shape[1]))) {
                return false;
              }
            }
          }
          return true;
        });
      }
      for (Future<Boolean> f : pool.invokeAll(tasks)) {
        check("directMt stable under concurrent use", f.get());
      }
    } catch (Exception e) {
      check("directMt stable under concurrent use: " + e, false);
    } finally {
      pool.shutdownNow();
    }
  }

  private static Object invokeRunDirectName(int words, int refs) throws Exception {
    var m = Codegen.class.getDeclaredMethod("runDirectName", int.class, int.class);
    m.setAccessible(true);
    try {
      return m.invoke(null, words, refs);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable cause = e.getCause();
      if (cause instanceof RuntimeException re) {
        throw re;
      }
      if (cause instanceof Error err) {
        throw err;
      }
      throw e;
    }
  }

  private static void refusalsClosed() {
    try {
      invokeRunDirectName(-1, -1);
      check("runDirectName(-1,-1) refuses", false);
    } catch (IllegalArgumentException expected) {
      check("runDirectName(-1,-1) refuses", true);
    } catch (Throwable other) {
      check("runDirectName(-1,-1) refuses (threw " + other.getClass().getSimpleName() + ")", false);
    }
    try {
      invokeRunDirectName(99, 99);
      check("runDirectName(99,99) refuses", false);
    } catch (IllegalArgumentException expected) {
      check("runDirectName(99,99) refuses", true);
    } catch (Throwable other) {
      check("runDirectName(99,99) refuses (threw " + other.getClass().getSimpleName() + ")", false);
    }
    try {
      Object name = invokeRunDirectName(1, 1);
      check("runDirectName(1,1) valid", "runDirectW1R1".equals(name));
    } catch (Throwable other) {
      check("runDirectName(1,1) valid: " + other, false);
    }
  }

  /** Runs every section. Returns the failure count. */
  public static int run() {
    checks = 0;
    failures = 0;
    try {
      cacheIdentity();
    } catch (Exception e) {
      check("identity section runs: " + e, false);
    }
    try {
      hoistedConstants();
    } catch (Exception e) {
      check("constants section runs: " + e, false);
    }
    try {
      concurrentIdentity();
    } catch (Exception e) {
      check("concurrency section runs: " + e, false);
    }
    try {
      refusalsClosed();
    } catch (Exception e) {
      check("refusal section runs: " + e, false);
    }
    System.out.println("checks=" + checks + " failures=" + failures);
    return failures;
  }

  public static void main(String[] args) {
    if (run() != 0) {
      System.exit(1);
    }
  }
}
