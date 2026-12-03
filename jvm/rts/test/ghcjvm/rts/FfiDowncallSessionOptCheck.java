// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Lane {@code perf-ffi-foreignptr-opt-p0} triad: the fused downcall errno
 * session (see Note [Downcall errno session] in {@link MallocOps}).
 *
 * <p>The legacy non-leaf downcall legs ({@code invokeForeignPlan0L..6L},
 * the raw-addr hit path, the boxed plan path, and the heap-critical path)
 * fetched the current thread three times per call (one per stripe probe
 * plus the virtual-thread guard) and re-probed the {@link DeviceErrno}
 * stripe table on every call even though the cell object is per-carrier
 * stable. The fused session fetches the thread once, reuses it for the
 * {@link MallocOps#fastCarrierState} probe and the virtual-thread guard,
 * and memoizes the {@link DeviceErrno} pin in the thread-confined carrier
 * state on platform carriers. This check pins the contract that fusion
 * preserves:
 *
 * <ul>
 *   <li>regression: the pin memo starts cold, engages after the first
 *       non-leaf downcall on a platform carrier, and never engages on
 *       virtual threads; unboxed and boxed legs answer identical values.</li>
 *   <li>{@code +}: valid behavior that must stay green — exact errno
 *       publish/capture (bound and unbound fibers, both carriers of a
 *       thread pair), the two C-stdio marks per non-leaf call on both the
 *       unboxed and boxed legs, fd-ordering classification, and correct
 *       values across arities and carrier threads.</li>
 *   <li>{@code -}: fail-closed behavior — unknown and dynamic symbols
 *       refuse loudly (never a silent zero), and an unbound call-site
 *       symbol keeps the exact per-call classification with identical
 *       values.</li>
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other
 * RTS checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero.
 */
public final class FfiDowncallSessionOptCheck {
  private FfiDowncallSessionOptCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regressionMemoShape();
    } catch (Throwable t) {
      check("ses-reg-ran", false, t.toString());
    }
    try {
      positiveSession();
    } catch (Throwable t) {
      check("ses-pos-ran", false, t.toString());
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("ses-neg-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("ses-downcall-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- fixtures

  /** Abs resolved once per section (link-time state, never per-call). */
  private static Object absPlan() {
    Object plan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    if (plan == null) {
      throw new IllegalStateException("abs plan did not resolve");
    }
    return plan;
  }

  private static void expectRefused(String name, Runnable action) {
    try {
      action.run();
    } catch (IllegalStateException e) {
      check(
          name,
          e.getMessage() != null && e.getMessage().contains("REFUSED"),
          "wrong refusal: " + e);
      return;
    } catch (Throwable t) {
      check(name, false, "wrong exception: " + t);
      return;
    }
    check(name, false, "did not refuse");
  }

  // ---------------------------------------------------------- regression

  private static void regressionMemoShape() throws Exception {
    // A virgin platform carrier has no memoized pin: run on a fresh thread
    // so earlier sections (or the harness) cannot have populated it.
    AtomicReference<Boolean> cold = new AtomicReference<>();
    AtomicReference<Boolean> engaged = new AtomicReference<>();
    AtomicLong got = new AtomicLong(-1L);
    Thread t =
        new Thread(
            () -> {
              cold.set(MallocOps.hasMemoizedErrnoPinForTest());
              Object plan = absPlan();
              got.set(MallocOps.invokeForeignPlan1L(plan, "abs", "int32->int32", -7L));
              engaged.set(MallocOps.hasMemoizedErrnoPinForTest());
            });
    t.start();
    t.join();
    check("ses-reg-memo-cold", Boolean.FALSE.equals(cold.get()), "got=" + cold.get());
    check("ses-reg-memo-engages", Boolean.TRUE.equals(engaged.get()), "got=" + engaged.get());
    check("ses-reg-1l-value", got.get() == 7L, "got=" + got.get());
    // Unboxed and boxed legs answer identically on the same plan.
    Object plan = absPlan();
    long unboxed = MallocOps.invokeForeignPlan1L(plan, "abs", "int32->int32", -999L);
    Object boxed = MallocOps.invokeForeignPlan(plan, "abs", "int32->int32", new Object[] {-999L});
    check(
        "ses-reg-boxed-parity",
        unboxed == 999L && boxed instanceof Number n && n.longValue() == 999L,
        "unboxed=" + unboxed + " boxed=" + boxed);
    // The zero-arity leg answers identically to the boxed path.
    Object getpid = MallocOps.resolveDowncallPlan("getpid", "->int32");
    if (getpid == null) {
      check("ses-reg-0l-plan", false, "getpid did not resolve");
    } else {
      long zero = MallocOps.invokeForeignPlan0L(getpid, "getpid", "->int32");
      Object boxedPid = MallocOps.invokeForeignPlan(getpid, "getpid", "->int32", new Object[0]);
      check(
          "ses-reg-0l-parity",
          zero > 0 && boxedPid instanceof Number n && n.longValue() == zero,
          "zero=" + zero + " boxed=" + boxedPid);
    }
  }

  // ---------------------------------------------------------- (+)

  private static void positiveSession() throws Exception {
    Object plan = absPlan();
    // Exact C-stdio contract on the fused legs: two marks per non-leaf call.
    long before1L = MallocOps.stdioDirtyCount();
    long v = MallocOps.invokeForeignPlan1L(plan, "abs", "int32->int32", -7L);
    long after1L = MallocOps.stdioDirtyCount();
    check("ses-pos-1l-value", v == 7L, "got=" + v);
    check(
        "ses-pos-1l-stdiobumps",
        after1L - before1L == 2L,
        "bumps=" + (after1L - before1L));
    long beforeBoxed = MallocOps.stdioDirtyCount();
    Object bv =
        MallocOps.invokeForeignPlan(plan, "abs", "int32->int32", new Object[] {-7L});
    long afterBoxed = MallocOps.stdioDirtyCount();
    check(
        "ses-pos-boxed-value",
        bv instanceof Number n && n.longValue() == 7L,
        "got=" + bv);
    check(
        "ses-pos-boxed-stdiobumps",
        afterBoxed - beforeBoxed == 2L,
        "bumps=" + (afterBoxed - beforeBoxed));
    // fd-ordering classification is unchanged by the fusion.
    check(
        "ses-pos-fdordering",
        MallocOps.isFdOrderingSymbol("write") && !MallocOps.isFdOrderingSymbol("abs"),
        "write/abs misclassified");
    // Errno publish/capture through the memoized pin: a C leaf that never
    // touches errno returns the published value, on the host cell when no
    // fiber is bound ...
    Fiber savedBound = DeviceErrno.bindFiber(null);
    int savedHost;
    try {
      savedHost = DeviceErrno.get();
      DeviceErrno.set(41);
      long r = MallocOps.invokeForeignPlan1L(plan, "abs", "int32->int32", -3L);
      check("ses-pos-errno-value", r == 3L, "got=" + r);
      check("ses-pos-errno-preserved", DeviceErrno.get() == 41, "errno=" + DeviceErrno.get());
      DeviceErrno.set(savedHost);
    } finally {
      DeviceErrno.unbindFiber(savedBound);
    }
    // ... and on the fiber cell when one is bound (the memoized pin
    // re-reads the live bound fiber on every access).
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Fiber prev = DeviceErrno.bindFiber(f);
    try {
      DeviceErrno.set(43);
      long r = MallocOps.invokeForeignPlan1L(plan, "abs", "int32->int32", -5L);
      check("ses-pos-bound-value", r == 5L, "got=" + r);
      check("ses-pos-bound-errno", DeviceErrno.get() == 43, "errno=" + DeviceErrno.get());
      check("ses-pos-bound-cell", f.deviceErrno == 43, "cell=" + f.deviceErrno);
    } finally {
      DeviceErrno.unbindFiber(prev);
    }
    // Two platform carriers keep independent sessions (thread-confinement:
    // no cross-talk through the memo).
    AtomicLong a1 = new AtomicLong(-1L);
    AtomicLong a2 = new AtomicLong(-1L);
    AtomicReference<Boolean> m1 = new AtomicReference<>();
    AtomicReference<Boolean> m2 = new AtomicReference<>();
    Thread c1 =
        new Thread(
            () -> {
              Fiber saved = DeviceErrno.bindFiber(null);
              try {
                DeviceErrno.set(11);
                a1.set(MallocOps.invokeForeignPlan1L(plan, "abs", "int32->int32", -11L));
                m1.set(MallocOps.hasMemoizedErrnoPinForTest());
                DeviceErrno.set(0);
              } finally {
                DeviceErrno.unbindFiber(saved);
              }
            });
    Thread c2 =
        new Thread(
            () -> {
              Fiber saved = DeviceErrno.bindFiber(null);
              try {
                DeviceErrno.set(22);
                a2.set(MallocOps.invokeForeignPlan1L(plan, "abs", "int32->int32", -22L));
                m2.set(MallocOps.hasMemoizedErrnoPinForTest());
                DeviceErrno.set(0);
              } finally {
                DeviceErrno.unbindFiber(saved);
              }
            });
    c1.start();
    c2.start();
    c1.join();
    c2.join();
    check("ses-pos-carrier-values", a1.get() == 11L && a2.get() == 22L, a1 + "/" + a2);
    check(
        "ses-pos-carrier-memos",
        Boolean.TRUE.equals(m1.get()) && Boolean.TRUE.equals(m2.get()),
        m1 + "/" + m2);
    // Virtual threads never memoize (carrier migration) but answer
    // identically through the fresh-probe fallback.
    AtomicLong vv = new AtomicLong(-1L);
    AtomicReference<Boolean> vm = new AtomicReference<>();
    Thread vt =
        Thread.ofVirtual()
            .start(
                () -> {
                  vv.set(MallocOps.invokeForeignPlan1L(plan, "abs", "int32->int32", -9L));
                  vm.set(MallocOps.hasMemoizedErrnoPinForTest());
                });
    vt.join();
    check("ses-pos-virtual-value", vv.get() == 9L, "got=" + vv.get());
    check("ses-pos-virtual-no-memo", Boolean.FALSE.equals(vm.get()), "got=" + vm.get());
  }

  // ---------------------------------------------------------- (-)

  private static void negativeRefusals() {
    // Unknown symbols refuse loudly on the fused legs, never silently zero.
    Object missing = MallocOps.resolveDowncallPlan("no_such_fn_xyz_abc", "int32->int32");
    expectRefused(
        "ses-neg-unknown-1l",
        () ->
            MallocOps.invokeForeignPlan1L(
                missing, "no_such_fn_xyz_abc", "int32->int32", 1L));
    expectRefused(
        "ses-neg-unknown-boxed",
        () ->
            MallocOps.invokeForeignPlan(
                missing, "no_such_fn_xyz_abc", "int32->int32", new Object[] {1L}));
    // Dynamic targets without an address refuse loudly.
    Object dyn = MallocOps.resolveDowncallPlan("<dynamic>", "int32->int32");
    check("ses-neg-dynamic-unplanned", dyn == null, "got=" + dyn);
    expectRefused(
        "ses-neg-dynamic-1l",
        () -> MallocOps.invokeForeignPlan1L(dyn, "<dynamic>", "int32->int32", 1L));
    // An unbound call-site symbol keeps the exact per-call classification
    // with identical values (the plan still executes; only the fd-ordering
    // bit is recomputed).
    Object plan = absPlan();
    long viaOther = MallocOps.invokeForeignPlan1L(plan, "labs", "int32->int32", -13L);
    check("ses-neg-unbound-value", viaOther == 13L, "got=" + viaOther);
  }
}
