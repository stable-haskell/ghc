// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Wave 34AH focused check: the real/eff/CSD stale-proxy steady-state fix
 * and the ffi-downcall-upcall fast-path contracts.
 *
 * <p>Part 1 (CSD): nofib real/eff/CSD is a dictionary-passing recursive
 * worker (three dictionary formals plus an unboxed Int counter, dispatching
 * per step through a dictionary application). ConstructorSpecializePass
 * performs zero rewrites on both CSD modules with byte-identical pipeline
 * output (pinned by Wave34AFCsdAndJsonCheck), so the 8.30x to 65.45x
 * regression sits in the runtime link layer: a PAP that captures a lazy
 * FUNC proxy before its owner's wave materializes keeps that proxy
 * identity forever (import arrays are patched, PAPs are not). Every enter
 * through the stale proxy re-ran synchronized materialization plus a
 * registry and import-table scan. LazyImportCode now records the winning
 * owner entry on first resolution and tail-calls it directly afterwards
 * with identical semantics (defined entries are never replaced; the
 * volatile write follows materialization). The link legs below pin the
 * steady-state contract: repeated enters reach the real entry, the
 * resolved target is reused without re-resolution, cross-module direct
 * sites link exactly once, and fallback sites freeze at most once.
 *
 * <p>Part 2 (FFI): the unsafe-downcall and foreignptr-finalize loops share
 * the verified-leaf direct downcall path (exact-type MethodHandle bound at
 * link, no carrier lookup, no errno segment, no per-call re-link) and the
 * Weak Haskell-finalizer lifecycle (single-finalizer fast path, O(1)
 * registry unlink, exactly-once action publication). The FFI legs below
 * pin those contracts: Pap function values allocate once, ImportBootstrap
 * sites do not re-resolve per call, Weak lifecycles publish exactly once
 * with no registry growth, unknown C finalizers refuse fail-closed, and
 * the downcall-plan edges (dynamic/wrapper Schaefers, null frees,
 * post-call checks, fd-ordering classification) stay exact.
 *
 * <p>Run: java -cp &lt;rts&gt;:&lt;rts-test&gt;
 * ghcjvm.rts.Wave34AHCsdAndFfiCheck. Exits nonzero on any failure.
 */
public final class Wave34AHCsdAndFfiCheck {
  private Wave34AHCsdAndFfiCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(boolean cond, String name, String detail) {
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** Counting target entry shared by the link legs. */
  private static final class CountingCode extends Code {
    int runs;

    @Override
    public Info info(int label) {
      return Info.blockWithFormal(this, label, Abi.FUNCTION, "w34ah-t", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.w[0] = 7L;
      return Abi.RETURN;
    }
  }

  public static void main(String[] args) throws Exception {
    boolean savedFlat = Pap.isFlatPapEnabled();
    try {
      linkProxySteadyState();
      linkProxyCacheReuse();
      importDirectConstant();
      importFallbackFreezeOnce();
      papOfFunctionIdentity();
      weakHaskellFinalizerLifecycle();
      weakNoActionFinalize();
      weakFailClosed();
      ffiPlanAndCallEdges();
    } finally {
      Pap.setFlatPapEnabled(savedFlat);
      ImportBootstrap.resetForTests();
    }
    System.out.println(
        "Wave34AHCsdAndFfiCheck: " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.exit(1);
    }
  }

  /**
   * A PAP captured over a lazy FUNC proxy reaches the real owner entry on
   * every enter, before and after the steady-state cache engages.
   */
  private static void linkProxySteadyState() {
    try {
      Linker link = new Linker(Map.of());
      Field fastTableF = Linker.class.getDeclaredField("fastTable");
      fastTableF.setAccessible(true);
      fastTableF.set(link, List.of("M"));
      CountingCode real = new CountingCode();
      Field fastCodeF = Linker.class.getDeclaredField("fastCode");
      fastCodeF.setAccessible(true);
      fastCodeF.set(link, new Code[] {real});
      Class<?> lazyCls = Class.forName("ghcjvm.rts.Linker$LazyImportCode");
      Constructor<?> ctor =
          lazyCls.getDeclaredConstructor(Linker.class, int.class, int.class);
      ctor.setAccessible(true);
      Object lazy = ctor.newInstance(link, 0, 7);
      Info proxy =
          Info.blockWithFormal((Code) lazy, 7, Abi.FUNCTION, "w34ah-proxy", 0, 0, 1, 0, 0);
      Method bind = lazyCls.getDeclaredMethod("bind", Info.class);
      bind.setAccessible(true);
      bind.invoke(lazy, proxy);
      Fiber f = freshFiber();
      int first = ((Code) lazy).run(7, f);
      int second = ((Code) lazy).run(7, f);
      check(first == Abi.RETURN && second == Abi.RETURN && real.runs == 2
          && f.w[0] == 7L, "w34ah-link-proxy-steady-state",
          "first=" + first + " second=" + second + " runs=" + real.runs);
    } catch (Exception e) {
      check(false, "w34ah-link-proxy-steady-state", String.valueOf(e));
    }
  }

  /**
   * The second enter does not re-resolve: with the recorded owner entry
   * withdrawn (simulating any later registry state), the cached target
   * still dispatches instead of failing loudly.
   */
  private static void linkProxyCacheReuse() {
    try {
      Linker link = new Linker(Map.of());
      Field fastTableF = Linker.class.getDeclaredField("fastTable");
      fastTableF.setAccessible(true);
      fastTableF.set(link, List.of("M"));
      CountingCode real = new CountingCode();
      Field fastCodeF = Linker.class.getDeclaredField("fastCode");
      fastCodeF.setAccessible(true);
      Code[] table = new Code[] {real};
      fastCodeF.set(link, table);
      Class<?> lazyCls = Class.forName("ghcjvm.rts.Linker$LazyImportCode");
      Constructor<?> ctor =
          lazyCls.getDeclaredConstructor(Linker.class, int.class, int.class);
      ctor.setAccessible(true);
      Object lazy = ctor.newInstance(link, 0, 7);
      Info proxy =
          Info.blockWithFormal((Code) lazy, 7, Abi.FUNCTION, "w34ah-proxy", 0, 0, 1, 0, 0);
      Method bind = lazyCls.getDeclaredMethod("bind", Info.class);
      bind.setAccessible(true);
      bind.invoke(lazy, proxy);
      Fiber f = freshFiber();
      int first = ((Code) lazy).run(7, f);
      table[0] = null;
      int second = ((Code) lazy).run(7, f);
      check(first == Abi.RETURN && second == Abi.RETURN && real.runs == 2,
          "w34ah-link-proxy-cache-reuse",
          "first=" + first + " second=" + second + " runs=" + real.runs);
    } catch (Exception e) {
      check(false, "w34ah-link-proxy-cache-reuse", String.valueOf(e));
    }
  }

  /**
   * A registered cross-module direct target links a ConstantCallSite once:
   * no per-call registry traffic on the CSD hot loop shape.
   */
  private static void importDirectConstant() {
    try {
      ImportBootstrap.resetForTests();
      CountingCode code = new CountingCode();
      Info target =
          Info.blockWithFormal(code, 3, Abi.FUNCTION, "dep", 1, 0, 1, 0, 0);
      ImportBootstrap.register("u", "M", "dep", target);
      CallSite site =
          ImportBootstrap.bootstrap(MethodHandles.lookup(), "dep",
              MethodType.methodType(int.class, Fiber.class, long.class),
              "u", "M", "dep", 1);
      boolean constant = site instanceof ConstantCallSite;
      Fiber f = freshFiber();
      Object out = site.getTarget().invoke(f, 5L);
      int rc = ((Number) out).intValue();
      check(constant && rc == Abi.RETURN && code.runs == 1 && f.w[0] == 7L,
          "w34ah-import-direct-constant",
          "constant=" + constant + " rc=" + rc + " runs=" + code.runs);
    } catch (Throwable e) {
      check(false, "w34ah-import-direct-constant", String.valueOf(e));
    }
  }

  /**
   * An unregistered site links a MutableCallSite fallback that freezes at
   * most once: the first call resolves and freezes, later calls reuse the
   * frozen target without re-resolution churn.
   */
  private static void importFallbackFreezeOnce() {
    try {
      ImportBootstrap.resetForTests();
      CallSite site =
          ImportBootstrap.bootstrap(MethodHandles.lookup(), "late",
              MethodType.methodType(int.class, Fiber.class, long.class),
              "u2", "N", "late", 1);
      check(site instanceof MutableCallSite && !(site instanceof ConstantCallSite),
          "w34ah-import-fallback-mutable", "site=" + site.getClass().getName());
      CountingCode code = new CountingCode();
      Info target =
          Info.blockWithFormal(code, 3, Abi.FUNCTION, "late", 1, 0, 1, 0, 0);
      ImportBootstrap.register("u2", "N", "late", target);
      Object fallback = site.getTarget();
      Fiber f = freshFiber();
      int first = ((Number) site.dynamicInvoker().invoke(f, 5L)).intValue();
      Object frozen = site.getTarget();
      Fiber f2 = freshFiber();
      int second = ((Number) site.dynamicInvoker().invoke(f2, 5L)).intValue();
      Object still = site.getTarget();
      check(first == Abi.RETURN && second == Abi.RETURN && code.runs == 2
          && frozen != fallback && still == frozen,
          "w34ah-import-fallback-freeze-once",
          "first=" + first + " second=" + second + " runs=" + code.runs);
    } catch (Throwable e) {
      check(false, "w34ah-import-fallback-freeze-once", String.valueOf(e));
    }
  }

  /**
   * Unknown function application allocates no PAP per call: ofFunction
   * returns the cached empty PAP, pinning the per-iteration cost of
   * higher-order loops (the ffi-downcall-upcall downcalls loop applies its
   * function argument every iteration).
   */
  private static void papOfFunctionIdentity() {
    try {
      Pap.setFlatPapEnabled(true);
      CountingCode code = new CountingCode();
      Info fun =
          Info.blockWithFormal(code, 9, Abi.FUNCTION, "w34ah-fn", 0, 0, 1, 0, 0);
      Pap first = Pap.ofFunction(fun);
      Pap second = Pap.ofFunction(fun);
      check(first != null && first == second, "w34ah-pap-offunction-identity",
          "same=" + (first == second));
    } catch (Throwable e) {
      check(false, "w34ah-pap-offunction-identity", String.valueOf(e));
    }
  }

  /** Fresh heap triple for the Weak legs (thunks are heap values). */
  private static Thunk[] heapTriple(CountingCode code) {
    return new Thunk[] {
      new Thunk(Info.thunk(code, 0, "w34ah-k")),
      new Thunk(Info.thunk(code, 1, "w34ah-v")),
      new Thunk(Info.thunk(code, 2, "w34ah-a")),
    };
  }

  /**
   * Haskell-finalizer lifecycle (the foreignptr-finalize shape): mk,
   * live dereference, explicit finalize publishing the action exactly
   * once, dead reads, idempotent re-finalize, and no registry growth.
   */
  private static void weakHaskellFinalizerLifecycle() {
    try {
      CountingCode code = new CountingCode();
      int base = Weak.registrySize();
      Fiber f = freshFiber();
      Thunk[] triple = heapTriple(code);
      int st = Weak.mk(f, triple[0], triple[1], triple[2]);
      check(st == Abi.RETURN && f.r[0] instanceof Weak, "w34ah-weak-mk",
          "st=" + st);
      Weak w = (Weak) f.r[0];
      int d = Weak.deRef(f, w);
      check(d == Abi.RETURN && f.w[0] == 1L && f.r[0] == triple[1],
          "w34ah-weak-deref-live", "d=" + d);
      int fin = Weak.finalizeExplicit(f, w);
      check(fin == Abi.RETURN && f.w[0] == 1L && f.r[0] == triple[2],
          "w34ah-weak-finalize-publish-once", "fin=" + fin);
      int d2 = Weak.deRef(f, w);
      check(d2 == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
          "w34ah-weak-deref-dead", "d2=" + d2);
      Fiber f2 = freshFiber();
      int fin2 = Weak.finalizeExplicit(f2, w);
      check(fin2 == Abi.RETURN && f2.w[0] == 0L && f2.r[0] == Weak.DUMMY,
          "w34ah-weak-finalize-idempotent", "fin2=" + fin2);
      check(Weak.registrySize() == base, "w34ah-weak-registry-stable",
          "base=" + base + " now=" + Weak.registrySize());
    } catch (Throwable e) {
      check(false, "w34ah-weak-haskell-finalizer-lifecycle", String.valueOf(e));
    }
  }

  /** Finalize without an action reports absence without failing. */
  private static void weakNoActionFinalize() {
    try {
      CountingCode code = new CountingCode();
      Fiber f = freshFiber();
      Thunk[] triple = heapTriple(code);
      int st = Weak.mkNoFinalizer(f, triple[0], triple[1]);
      check(st == Abi.RETURN && f.r[0] instanceof Weak, "w34ah-weak-mk-nofinalizer",
          "st=" + st);
      Weak w = (Weak) f.r[0];
      int fin = Weak.finalizeExplicit(f, w);
      check(fin == Abi.RETURN && f.w[0] == 0L && f.r[0] == Weak.DUMMY,
          "w34ah-weak-finalize-no-action", "fin=" + fin + " w0=" + f.w[0]);
    } catch (Throwable e) {
      check(false, "w34ah-weak-no-action-finalize", String.valueOf(e));
    }
  }

  /** Malformed weak operations refuse fail-closed instead of inserting. */
  private static void weakFailClosed() {
    try {
      CountingCode code = new CountingCode();
      Fiber f = freshFiber();
      Thunk[] triple = heapTriple(code);
      int badMk = Weak.mk(f, new Object(), triple[1], triple[2]);
      check(badMk != Abi.RETURN, "w34ah-weak-mk-refuses-nonheap",
          "st=" + badMk);
      Fiber f2 = freshFiber();
      Thunk[] triple2 = heapTriple(code);
      int st = Weak.mkNoFinalizer(f2, triple2[0], triple2[1]);
      Weak w = st == Abi.RETURN ? (Weak) f2.r[0] : null;
      Fiber f3 = freshFiber();
      int badTarget = Weak.addC(f3, new Object(), new Object(), 0L, new Object(), w);
      check(w != null && badTarget != Abi.RETURN, "w34ah-weak-addc-refuses-nonaddr",
          "st=" + badTarget);
      Fiber f4 = freshFiber();
      int unknownFn = Weak.addC(f4, Addr.pure(0x1234L), Addr.nullAddr(), 0L,
          Addr.nullAddr(), w);
      check(unknownFn != Abi.RETURN, "w34ah-weak-addc-refuses-unknown-fn",
          "st=" + unknownFn);
    } catch (Throwable e) {
      check(false, "w34ah-weak-fail-closed", String.valueOf(e));
    }
  }

  /**
   * Downcall-plan and call edges shared by the FFI loops: dynamic and
   * wrapper symbols never plan-link, null frees stay silent no-ops, a
   * fresh fiber has no pending post-call work, and fd-ordering
   * classification keeps C stdio ordering exact.
   */
  private static void ffiPlanAndCallEdges() {
    try {
      Object dyn = MallocOps.resolveDowncallPlan("<dynamic>", "word32->word32");
      Object wrap = MallocOps.resolveDowncallPlan("wrapper", "word32->word32");
      check(dyn == null && wrap == null, "w34ah-ffi-no-plan-for-indirect",
          "dyn=" + dyn + " wrap=" + wrap);
      boolean freed = true;
      try {
        MallocOps.free(null);
        MallocOps.free(Addr.nullAddr());
      } catch (Throwable e) {
        freed = false;
      }
      check(freed, "w34ah-ffi-free-null-silent", "threw");
      int post = MallocOps.checkPostCall(freshFiber());
      check(post == 0, "w34ah-ffi-check-post-call-quiet", "post=" + post);
      check(MallocOps.isFdOrderingSymbol("write")
          && !MallocOps.isFdOrderingSymbol("bench_transform"),
          "w34ah-ffi-fd-ordering-classification", "write/bench_transform");
    } catch (Throwable e) {
      check(false, "w34ah-ffi-plan-and-call-edges", String.valueOf(e));
    }
  }
}
