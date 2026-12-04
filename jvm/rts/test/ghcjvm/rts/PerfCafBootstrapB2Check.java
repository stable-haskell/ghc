// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.InputStream;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Perf B2 cold &amp; steady CAF access / bootstrap check (Goal 0005,
 * P0 {@code perf-parity-100pct}, INV-QUAL-007 {@code +}/{@code -}/regression
 * triad for the Wave 22B keyed/bootstrap repair).
 *
 * <p>Defect: every {@code invokedynamic} CAF load bound four slow-path
 * arguments and re-concatenated {@code module + "." + symbol} on every miss,
 * then read the thunk slot twice ({@code stateAcquire} plus {@code payload}:
 * two polls, two fences). The repair (lane files only) binds one precomputed
 * key per site, seals through one fused {@code payloadIfIndirect} acquire
 * with identical verdicts, skips the link-stage {@link ThreadLocal} probe
 * while no stage is active, and outlines cold fault strings out of the hot
 * entry/link methods. Steady state is unchanged (a sealed site targets a
 * {@code MethodHandles.constant}, so hot reads are a constant load), and the
 * claim/black-hole/update machine, owner-death revert and retry, exception
 * replay, multi-capability contention, {@code INV-RTS-003} (no
 * {@code <clinit>}, no sticky failure) and exact {@code VarHandle}/JMM
 * ordering are untouched (INV-RTS-001..004, INV-STACK-001..005,
 * INV-QUAL-006: no benchmark, symbol, or posture special-casing).
 *
 * <p>Layout follows the INV-QUAL-007 triad:
 *
 * <ul>
 *   <li>regression ({@code reg.*}): failing-first pins. They fail against
 *       the pre-change classes (built from {@code HEAD} production sources)
 *       and pass after: the keyed slow-path method, the fused single-acquire
 *       seal shape, the keyed site binding, the staged-link counter, and the
 *       sealed steady-state value. Behaviour legs use only stable APIs plus
 *       reflection so the same check compiles against both eras.
 *   <li>positives ({@code pos.*}): valid boundary inputs across the repaired
 *       paths — concurrent contention, staged-link visibility, demand-hook
 *       materialization, multi-unit reset/re-seal, raise and chained-thunk
 *       non-seal arms, batched flush — green before and after.
 *   <li>negatives ({@code neg.*}): null descriptors/keys/cells, link-stage
 *       misuse and commit-conflict rollback, self-loop (no hang, returns the
 *       cell), missing-cell refusal, entry-argument and guard-shape
 *       refusals — green before and after, failing closed.
 *   <li>JMM ({@code jmm.*}): single published value under seal races,
 *       reset visibility, seal visibility after the batched fence.
 * </ul>
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.PerfCafBootstrapB2Check}
 * (plus {@code -Xverify:all} by default and {@code -Xint} in the triad).
 * Exits nonzero on any failure. Static size/concat gates (method
 * {@code Code} length {@code <= 325}B, zero string concatenation on the miss
 * path) live in {@code tests/bench/test_perf_caf_bootstrap_b2_triad.py},
 * which also runs this check pre/post plus the CAF neighbours.
 */
public final class PerfCafBootstrapB2Check {
  private PerfCafBootstrapB2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ scaffolding

  /** A THUNK body returning a fixed value (never runs unless forced). */
  private static final class ValBody extends Code {
    private final Info self;
    private final Object value;

    ValBody(String name, Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** A FUNCTION body (formal-1/0-lane IO action shape); runs only if entered. */
  private static final class ActBody extends Code {
    private final Info self;
    private final Object result;

    ActBody(String name, Object result) {
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private record Outcome(int status, Fiber fiber) {}

  private static Outcome runRoot(Info entry, int stackLimit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, stackLimit, false);
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int st = Dispatcher.run(f);
    return new Outcome(st, f);
  }

  private static Con con(long payload) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {payload}, new Object[0]);
  }

  private static Object bootstrapSite(String unit, String module, String symbol) {
    return CafBootstrap.bootstrap(
        MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, unit, module, symbol);
  }

  private static Object legacyGet(Object site, String unit, String module, String symbol) {
    return CafBootstrap.slowGet((CafBootstrap.CafSite) site, unit, module, symbol);
  }

  /** Reflective handle to the new keyed slow path (absent pre-change). */
  private static Method keyedSlowPath() throws NoSuchMethodException {
    Method m =
        CafBootstrap.class.getDeclaredMethod(
            "slowGetKeyed", CafBootstrap.CafSite.class, String.class);
    m.setAccessible(true);
    return m;
  }

  private static Object keyedGet(Method keyed, Object site, String key) throws Exception {
    return keyed.invoke(null, site, key);
  }

  /**
   * Register {@code cell}, link a site, and resolve through the keyed path.
   * Stashes the site for the sealed-state assertions.
   */
  private static final ConcurrentHashMap<String, Object> SITE_CACHE = new ConcurrentHashMap<>();

  private static Object keyedProbe(
      Method keyed, String unit, String module, String symbol, Object cell) throws Exception {
    String key = module + "." + symbol;
    CafRegistry.register(key, cell);
    Object site = bootstrapSite(unit, module, symbol);
    SITE_CACHE.put(key, site);
    return keyedGet(keyed, site, key);
  }

  private static Object cachedSite(String module, String symbol) {
    return SITE_CACHE.get(module + "." + symbol);
  }

  /** Reflective handle to the new stage counter seam (absent pre-change). */
  private static Method stageCounter() throws NoSuchMethodException {
    Method m = CafRegistry.class.getDeclaredMethod("stageCountForTest");
    m.setAccessible(true);
    return m;
  }

  private static int stageCount(Method counter) throws Exception {
    return (Integer) counter.invoke(null);
  }

  /** Raw class bytes for static-shape pins (ASCII tokens verbatim in UTF8 CP). */
  private static byte[] classBytes(Class<?> clazz, String simpleResource) throws Exception {
    String name = simpleResource == null ? clazz.getSimpleName() + ".class" : simpleResource;
    try (InputStream in = clazz.getResourceAsStream(name)) {
      if (in == null) {
        throw new IllegalStateException("no class resource: " + name);
      }
      ByteArrayOutputStream out = new ByteArrayOutputStream();
      byte[] buf = new byte[8192];
      int n;
      while ((n = in.read(buf)) >= 0) {
        out.write(buf, 0, n);
      }
      return out.toByteArray();
    }
  }

  private static boolean bytesContain(byte[] haystack, String token) {
    byte[] needle = token.getBytes(StandardCharsets.UTF_8);
    outer:
    for (int i = 0; i + needle.length <= haystack.length; i++) {
      for (int j = 0; j < needle.length; j++) {
        if (haystack[i + j] != needle[j]) {
          continue outer;
        }
      }
      return true;
    }
    return false;
  }

  private static String outcome(Outcome o) {
    return "st=" + o.status() + " fault=" + o.fiber().faultMessage();
  }

  private static void isolate() {
    CafRegistry.resetForTests();
    CafBootstrap.resetForTest();
    CafBootstrap.clearDemandMaterializer();
    SITE_CACHE.clear();
  }

  private static Object invokeTarget(java.lang.invoke.CallSite site) {
    try {
      return site.getTarget().invoke();
    } catch (Throwable t) {
      throw new IllegalStateException(t);
    }
  }

  private static boolean expect(StringBuilder detail, String what, boolean ok) {
    if (!ok) {
      if (detail.length() > 0) {
        detail.append(' ');
      }
      detail.append(what);
    }
    return ok;
  }

  // ------------------------------------------------------------------ main

  public static void main(String[] args) throws Exception {
    regressionKeyedPresent();
    regressionFusedSingleAcquire();
    regressionSiteBindsKeyed();
    regressionStageCounter();
    regressionKeyedSealParity();
    regressionSteadySealStableValue();
    posConcurrentContention();
    posStagedLinkVisible();
    posDemandHook();
    posMultiUnitReset();
    posRaiseNeverSeals();
    posChainedThunkReturnsCell();
    posFlushBatched();
    posMissShapeSingleHook();
    negBootstrapArgs();
    negRegistryNulls();
    negLinkStageMisuse();
    negCommitConflictRollback();
    negSelfLoop();
    negMissingCell();
    negEntryArgs();
    negGuardRefusesNonAction();
    jmmSealPublishedOnce();
    jmmResetVisibility();
    jmmFlushSealVisible();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-caf-bootstrap-b2-cases " + passed);
  }

  // -------------------------------------------------------------- regression

  private static void regressionKeyedPresent() {
    isolate();
    boolean present;
    try {
      keyedSlowPath();
      present = true;
    } catch (NoSuchMethodException expected) {
      present = false;
    }
    check("reg.keyed-slow-path-present", present, "slowGetKeyed(CafSite,String) missing");
    isolate();
  }

  /** The fused seal peek uses one acquire and never the old pair. */
  private static void regressionFusedSingleAcquire() throws Exception {
    isolate();
    byte[] bytes = classBytes(CafBootstrap.class, null);
    boolean fused = bytesContain(bytes, "payloadIfIndirect");
    boolean paired = bytesContain(bytes, "stateAcquire");
    check("reg.fused-single-acquire", fused && !paired, "fused=" + fused + " paired=" + paired);
    isolate();
  }

  /** Sites bind the keyed handle, never the four-argument shape. */
  private static void regressionSiteBindsKeyed() throws Exception {
    isolate();
    byte[] bytes = classBytes(CafBootstrap.CafSite.class, "CafBootstrap$CafSite.class");
    boolean keyed = bytesContain(bytes, "slowGetKeyedHandle");
    boolean legacy =
        bytesContain(bytes, "slowGetHandle") && !bytesContain(bytes, "slowGetKeyedHandle");
    check("reg.cafsite-binds-keyed", keyed && !legacy, "keyed=" + keyed + " legacy=" + legacy);
    isolate();
  }

  /** The staged-link counter exists and balances across begin/end paths. */
  private static void regressionStageCounter() throws Exception {
    isolate();
    Method counter;
    try {
      counter = stageCounter();
    } catch (NoSuchMethodException expected) {
      check("reg.stage-counter-balanced", false, "stageCountForTest missing");
      isolate();
      return;
    }
    boolean ok = stageCount(counter) == 0;
    CafRegistry.beginLinkStage();
    ok = ok && stageCount(counter) == 1;
    CafRegistry.abortLinkStage();
    ok = ok && stageCount(counter) == 0;
    CafRegistry.beginLinkStage();
    CafRegistry.commitLinkStage();
    ok = ok && stageCount(counter) == 0;
    CafRegistry.beginLinkStage();
    CafRegistry.abortLinkStageIfActive();
    ok = ok && stageCount(counter) == 0;
    CafRegistry.abortLinkStageIfActive();
    ok = ok && stageCount(counter) == 0;
    check("reg.stage-counter-balanced", ok, "counter did not balance");
    isolate();
  }

  /**
   * Failing-first behaviour matrix over the keyed path: every cell shape
   * resolves exactly as the four-argument slow path does (identical
   * verdicts, seal only on {@link Con}/{@link Pap}).
   */
  private static void regressionKeyedSealParity() throws Exception {
    isolate();
    Method keyed;
    try {
      keyed = keyedSlowPath();
    } catch (NoSuchMethodException expected) {
      check("reg.keyed-seal-parity", false, "slowGetKeyed missing");
      isolate();
      return;
    }
    boolean ok = true;
    StringBuilder detail = new StringBuilder();
    // Unevaluated thunk: returns the cell, never seals.
    Thunk uneval = new Thunk(new ValBody("parity-uneval", con(1)).self);
    Object gotUneval = keyedProbe(keyed, "u-par", "ParUneval", "caf", uneval);
    ok &= expect(detail, "uneval-cell", gotUneval == uneval);
    ok &= expect(detail, "uneval-unsealed",
        !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) cachedSite("ParUneval", "caf")));
    // Black-holed (claimed) thunk: returns the cell, never seals.
    Thunk claimed = new Thunk(new ValBody("parity-claimed", con(2)).self);
    boolean claimedOk = claimed.tryClaimForTest();
    Object gotClaimed = keyedProbe(keyed, "u-par", "ParClaimed", "caf", claimed);
    ok &= expect(detail, "claimed", claimedOk && gotClaimed == claimed);
    // Con-published thunk: seals to the value.
    Con cv = con(3);
    Thunk pubCon = new Thunk(new ValBody("parity-pubcon", cv).self);
    pubCon.publish(cv);
    Object gotCon = keyedProbe(keyed, "u-par", "ParPubCon", "caf", pubCon);
    ok &= expect(detail, "pubcon-value", gotCon == cv);
    ok &= expect(detail, "pubcon-sealed",
        CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) cachedSite("ParPubCon", "caf")));
    // Pap-published thunk: seals to the value.
    Pap pap = Pap.ofFunction(new ActBody("parity-act", con(4)).self);
    Thunk pubPap = new Thunk(new ValBody("parity-pubpap", pap).self);
    pubPap.publish(pap);
    Object gotPap = keyedProbe(keyed, "u-par", "ParPubPap", "caf", pubPap);
    ok &= expect(detail, "pubpap-value", gotPap == pap);
    ok &= expect(detail, "pubpap-sealed",
        CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) cachedSite("ParPubPap", "caf")));
    // Raise closure: never seals, returns the cell.
    Thunk raise = new Thunk(new ValBody("parity-raise", con(5)).self);
    raise.publishRaise(new HsException(HsException.USER, "parity-boom"));
    Object gotRaise = keyedProbe(keyed, "u-par", "ParRaise", "caf", raise);
    ok &= expect(detail, "raise-cell", gotRaise == raise);
    ok &= expect(detail, "raise-unsealed",
        !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) cachedSite("ParRaise", "caf")));
    // Manifest Con cell: seals immediately at link.
    CafRegistry.register("ParManifest.caf", con(6));
    Object manifestSite = bootstrapSite("u-par", "ParManifest", "caf");
    ok &= expect(detail, "manifest-sealed",
        CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) manifestSite));
    // Non-thunk, non-value cell: returned as-is, never sealed.
    Object raw = new Object();
    Object gotRaw = keyedProbe(keyed, "u-par", "ParRaw", "caf", raw);
    ok &= expect(detail, "raw-cell", gotRaw == raw);
    ok &= expect(detail, "raw-unsealed",
        !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) cachedSite("ParRaw", "caf")));
    check("reg.keyed-seal-parity", ok, detail.length() == 0 ? null : detail.toString());
    isolate();
  }

  /**
   * Steady state: a sealed site's target is a stable constant — repeated
   * invocations return the identical instance with no re-seal.
   */
  private static void regressionSteadySealStableValue() throws Exception {
    isolate();
    Method keyed;
    try {
      keyed = keyedSlowPath();
    } catch (NoSuchMethodException expected) {
      check("reg.steady-seal-stable-value", false, "slowGetKeyed missing");
      isolate();
      return;
    }
    Con cv = con(7);
    Thunk cell = new Thunk(new ValBody("stable-body", cv).self);
    cell.publish(cv);
    CafRegistry.register("Stable.caf", cell);
    Object siteObj = bootstrapSite("u-stable", "Stable", "caf");
    java.lang.invoke.CallSite site = (java.lang.invoke.CallSite) siteObj;
    long sealsBefore = CafBootstrap.sealCountForTest();
    Object first = keyedGet(keyed, site, "Stable.caf");
    boolean ok = first == cv && CafBootstrap.isSealedForTest(site);
    ok = ok && CafBootstrap.sealCountForTest() == sealsBefore + 1;
    Object seen = invokeTarget(site);
    for (int i = 0; i < 2000; i++) {
      if (invokeTarget(site) != seen) {
        ok = false;
        break;
      }
    }
    ok = ok && seen == cv;
    // Steady-state reads go through the sealed target, never the slow path:
    // no re-seal, no counter movement.
    Object again = invokeTarget(site);
    ok = ok && again == cv && CafBootstrap.sealCountForTest() == sealsBefore + 1;
    check("reg.steady-seal-stable-value", ok, "target not stable");
    isolate();
  }

  // -------------------------------------------------------------- positives

  /** Concurrent misses/contention resolve to cell-or-value, then one value. */
  private static void posConcurrentContention() throws Exception {
    isolate();
    Con cv = con(11);
    Thunk cell = new Thunk(new ValBody("contend-body", cv).self);
    CafRegistry.register("Contend.caf", cell);
    Object siteObj = bootstrapSite("u-contend", "Contend", "caf");
    CafBootstrap.CafSite site = (CafBootstrap.CafSite) siteObj;
    int threads = 8;
    int iters = 500;
    CountDownLatch ready = new CountDownLatch(threads);
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> js = new ArrayList<>();
    List<Object> seen = Collections.synchronizedList(new ArrayList<>());
    AtomicReference<Throwable> err = new AtomicReference<>();
    for (int t = 0; t < threads; t++) {
      Thread j = new Thread(() -> {
        ready.countDown();
        try {
          go.await();
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          return;
        }
        try {
          for (int i = 0; i < iters; i++) {
            seen.add(legacyGet(site, "u-contend", "Contend", "caf"));
          }
        } catch (Throwable th) {
          err.compareAndSet(null, th);
        }
      });
      js.add(j);
      j.start();
    }
    ready.await();
    go.countDown();
    for (int i = 0; i < iters / 2; i++) {
      legacyGet(site, "u-contend", "Contend", "caf");
    }
    cell.publish(cv);
    for (Thread j : js) {
      j.join(120000);
    }
    Object tail = legacyGet(site, "u-contend", "Contend", "caf");
    boolean ok = err.get() == null && tail == cv && CafBootstrap.isSealedForTest(site);
    for (Object o : seen) {
      if (o != cell && o != cv) {
        ok = false;
        break;
      }
    }
    for (Thread j : js) {
      if (j.isAlive()) {
        ok = false;
        break;
      }
    }
    check("pos.concurrent-contention", ok,
        err.get() == null ? "tail=" + tail : String.valueOf(err.get()));
    isolate();
  }

  /** Staged registrations are visible on this thread, then commit. */
  private static void posStagedLinkVisible() {
    isolate();
    Con cv = con(12);
    CafRegistry.beginLinkStage();
    boolean ok;
    try {
      Object resident = CafRegistry.register("StagedMod.caf", cv);
      ok = resident == cv
          && CafRegistry.lookup("StagedMod.caf") == cv
          && CafRegistry.RUNTIME.get("StagedMod.caf") == cv;
      CafRegistry.commitLinkStage();
      ok = ok && CafRegistry.lookup("StagedMod.caf") == cv;
      CafRegistry.beginLinkStage();
      Object again = CafRegistry.register("StagedMod.caf", new Object());
      ok = ok && again == cv;
      CafRegistry.abortLinkStage();
      ok = ok && CafRegistry.lookup("StagedMod.caf") == cv;
    } finally {
      CafRegistry.abortLinkStageIfActive();
      isolate();
    }
    check("pos.staged-link-visible", ok, "staged visibility broke");
  }

  /** Demand hook materializes a deferred cell; hook failures stay loud. */
  private static void posDemandHook() {
    isolate();
    List<String> demanded = new ArrayList<>();
    Con cv = con(13);
    CafBootstrap.setDemandMaterializer(
        mod -> {
          demanded.add(mod);
          CafRegistry.register("Deferred.caf", cv);
          return true;
        });
    boolean ok;
    try {
      Object siteObj = bootstrapSite("u-def", "Deferred", "caf");
      Object got = legacyGet(siteObj, "u-def", "Deferred", "caf");
      ok = got == cv && demanded.size() == 1 && demanded.get(0).equals("Deferred");
    } finally {
      CafBootstrap.clearDemandMaterializer();
      isolate();
    }
    CafBootstrap.setDemandMaterializer(
        mod -> {
          throw new IllegalStateException("hook-boom");
        });
    boolean loud;
    try {
      Object siteObj = bootstrapSite("u-def2", "Deferred2", "caf");
      try {
        legacyGet(siteObj, "u-def2", "Deferred2", "caf");
        loud = false;
      } catch (IllegalStateException expected) {
        loud = "hook-boom".equals(expected.getMessage());
      }
    } finally {
      CafBootstrap.clearDemandMaterializer();
      isolate();
    }
    check("pos.demand-hook", ok && loud, "ok=" + ok + " loud=" + loud);
  }

  /** Independent units seal independently; reset unseals all; re-seal works. */
  private static void posMultiUnitReset() {
    isolate();
    Con a = con(21);
    Con b = con(22);
    CafRegistry.register("UnitA.caf", a);
    Thunk cellB = new Thunk(new ValBody("unitb-body", b).self);
    CafRegistry.register("UnitB.caf", cellB);
    Object siteA = bootstrapSite("u-a", "UnitA", "caf");
    Object siteB = bootstrapSite("u-b", "UnitB", "caf");
    boolean ok = CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteA)
        && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteB);
    cellB.publish(b);
    Object gotB = legacyGet(siteB, "u-b", "UnitB", "caf");
    ok = ok && gotB == b && CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteB);
    CafBootstrap.resetAll();
    ok = ok
        && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteA)
        && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteB);
    Object reA = legacyGet(siteA, "u-a", "UnitA", "caf");
    Object reB = legacyGet(siteB, "u-b", "UnitB", "caf");
    ok = ok && reA == a && reB == b
        && CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteA)
        && CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteB);
    Linker.resetCafSites();
    ok = ok
        && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteA)
        && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteB);
    check("pos.multi-unit-reset", ok, "unit isolation or reset broke");
    isolate();
  }

  /** A published synchronous failure never seals and stays re-raisable. */
  private static void posRaiseNeverSeals() {
    isolate();
    Thunk cell = new Thunk(new ValBody("raisebody", con(23)).self);
    cell.publishRaise(new HsException(HsException.USER, "sync-boom"));
    CafRegistry.register("RaiseCell.caf", cell);
    Object siteObj = bootstrapSite("u-raise", "RaiseCell", "caf");
    Object first = legacyGet(siteObj, "u-raise", "RaiseCell", "caf");
    Object second = legacyGet(siteObj, "u-raise", "RaiseCell", "caf");
    boolean ok = first == cell
        && second == cell
        && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteObj);
    check("pos.raise-never-seals", ok, "raise cell sealed or moved");
    isolate();
  }

  /** A thunk chained over an unevaluated thunk returns the cell, unsealed. */
  private static void posChainedThunkReturnsCell() {
    isolate();
    Thunk inner = new Thunk(new ValBody("chain-inner", con(24)).self);
    Thunk outer = new Thunk(new ValBody("chain-outer", con(25)).self);
    outer.publish(inner);
    CafRegistry.register("Chain.caf", outer);
    Object siteObj = bootstrapSite("u-chain", "Chain", "caf");
    Object got = legacyGet(siteObj, "u-chain", "Chain", "caf");
    boolean ok = got == outer && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteObj);
    inner.publish(con(24));
    Object got2 = legacyGet(siteObj, "u-chain", "Chain", "caf");
    ok = ok && got2 == outer && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteObj);
    check("pos.chained-thunk-returns-cell", ok, "chained cell sealed or moved");
    isolate();
  }

  /** The batched fence drains exactly the queued seals. */
  private static void posFlushBatched() {
    isolate();
    Con a = con(26);
    Con b = con(27);
    Thunk cellA = new Thunk(new ValBody("flush-a", a).self);
    Thunk cellB = new Thunk(new ValBody("flush-b", b).self);
    CafRegistry.register("FlushA.caf", cellA);
    CafRegistry.register("FlushB.caf", cellB);
    Object siteA = bootstrapSite("u-flush", "FlushA", "caf");
    Object siteB = bootstrapSite("u-flush", "FlushB", "caf");
    boolean ok = CafBootstrap.pendingSealCountForTest() == 0;
    cellA.publish(a);
    cellB.publish(b);
    legacyGet(siteA, "u-flush", "FlushA", "caf");
    legacyGet(siteB, "u-flush", "FlushB", "caf");
    ok = ok && CafBootstrap.pendingSealCountForTest() == 2;
    int fenced = CafBootstrap.flushPendingSeals();
    ok = ok && fenced == 2 && CafBootstrap.pendingSealCountForTest() == 0;
    ok = ok && CafBootstrap.flushPendingSeals() == 0;
    check("pos.flush-batched", ok, "fenced=" + fenced);
    isolate();
  }

  /** A miss runs the demand hook exactly once, then refuses loudly. */
  private static void posMissShapeSingleHook() {
    isolate();
    int[] hookRuns = {0};
    CafBootstrap.setDemandMaterializer(
        mod -> {
          hookRuns[0]++;
          return false;
        });
    boolean refused;
    try {
      Object siteObj = bootstrapSite("u-miss", "Missing", "caf");
      try {
        legacyGet(siteObj, "u-miss", "Missing", "caf");
        refused = false;
      } catch (IllegalStateException expected) {
        refused = expected.getMessage() != null && expected.getMessage().contains("no CAF cell");
      }
    } finally {
      CafBootstrap.clearDemandMaterializer();
      isolate();
    }
    check("pos.miss-shape-single-hook", refused && hookRuns[0] == 1,
        "refused=" + refused + " hookRuns=" + hookRuns[0]);
  }

  // -------------------------------------------------------------- negatives

  private static void negBootstrapArgs() {
    isolate();
    boolean nullUnit;
    try {
      CafBootstrap.bootstrap(
          MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, null, "M", "s");
      nullUnit = false;
    } catch (BootstrapMethodError expected) {
      nullUnit = true;
    }
    boolean nullModule;
    try {
      CafBootstrap.bootstrap(
          MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "u", null, "s");
      nullModule = false;
    } catch (BootstrapMethodError expected) {
      nullModule = true;
    }
    boolean nullSymbol;
    try {
      CafBootstrap.bootstrap(
          MethodHandles.lookup(), "caf", CafBootstrap.CALLSITE_TYPE, "u", "M", null);
      nullSymbol = false;
    } catch (BootstrapMethodError expected) {
      nullSymbol = true;
    }
    boolean badType;
    try {
      CafBootstrap.bootstrap(
          MethodHandles.lookup(),
          "caf",
          java.lang.invoke.MethodType.methodType(String.class),
          "u",
          "M",
          "s");
      badType = false;
    } catch (BootstrapMethodError expected) {
      badType = true;
    }
    check("neg.bootstrap-args", nullUnit && nullModule && nullSymbol && badType,
        "nullUnit=" + nullUnit + " nullModule=" + nullModule + " nullSymbol=" + nullSymbol
            + " badType=" + badType);
    isolate();
  }

  private static void negRegistryNulls() {
    isolate();
    boolean regNullKey;
    try {
      CafRegistry.register(null, new Object());
      regNullKey = false;
    } catch (IllegalArgumentException | NullPointerException expected) {
      regNullKey = true;
    }
    boolean regNullCell;
    try {
      CafRegistry.register("NullCell.caf", null);
      regNullCell = false;
    } catch (IllegalArgumentException | NullPointerException expected) {
      regNullCell = true;
    }
    boolean putNullKey;
    try {
      CafRegistry.RUNTIME.putIfAbsent(null, new Object());
      putNullKey = false;
    } catch (IllegalArgumentException expected) {
      putNullKey = true;
    }
    boolean getNullKey;
    try {
      CafRegistry.RUNTIME.get(null);
      getNullKey = false;
    } catch (IllegalArgumentException expected) {
      getNullKey = true;
    }
    boolean lookupNullKey;
    try {
      CafRegistry.lookup(null);
      lookupNullKey = false;
    } catch (IllegalArgumentException expected) {
      lookupNullKey = true;
    }
    check("neg.registry-nulls",
        regNullKey && regNullCell && putNullKey && getNullKey && lookupNullKey,
        "regNullKey=" + regNullKey + " regNullCell=" + regNullCell + " putNullKey=" + putNullKey
            + " getNullKey=" + getNullKey + " lookupNullKey=" + lookupNullKey);
    isolate();
  }

  private static void negLinkStageMisuse() {
    isolate();
    boolean commitIdle;
    try {
      CafRegistry.commitLinkStage();
      commitIdle = false;
    } catch (IllegalStateException expected) {
      commitIdle = true;
    }
    boolean abortIdle;
    try {
      CafRegistry.abortLinkStage();
      abortIdle = false;
    } catch (IllegalStateException expected) {
      abortIdle = true;
    }
    boolean nested;
    CafRegistry.beginLinkStage();
    try {
      try {
        CafRegistry.beginLinkStage();
        nested = false;
      } catch (IllegalStateException expected) {
        nested = true;
      }
    } finally {
      CafRegistry.abortLinkStage();
    }
    check("neg.link-stage-misuse", commitIdle && abortIdle && nested,
        "commitIdle=" + commitIdle + " abortIdle=" + abortIdle + " nested=" + nested);
    isolate();
  }

  /** A commit conflict refuses loudly and rolls back the burst's inserts. */
  @SuppressWarnings("unchecked")
  private static void negCommitConflictRollback() throws Exception {
    isolate();
    Field cellsField = CafRegistry.class.getDeclaredField("cells");
    cellsField.setAccessible(true);
    ConcurrentHashMap<String, Object> cells =
        (ConcurrentHashMap<String, Object>) cellsField.get(CafRegistry.RUNTIME);
    Object inserted = new Object();
    Object winner = new Object();
    CafRegistry.beginLinkStage();
    boolean refused;
    try {
      CafRegistry.RUNTIME.putIfAbsent("confx.k1", inserted);
      CafRegistry.RUNTIME.putIfAbsent("confx.k2", new Object());
      // Simulate a racing commit landing between staging and commit.
      cells.putIfAbsent("confx.k2", winner);
      try {
        CafRegistry.commitLinkStage();
        refused = false;
      } catch (IllegalStateException expected) {
        refused = expected.getMessage() != null && expected.getMessage().contains("confx.k2");
      }
    } finally {
      CafRegistry.abortLinkStageIfActive();
    }
    boolean rolledBack = cells.get("confx.k1") == null && cells.get("confx.k2") == winner;
    boolean balanced;
    try {
      balanced = stageCount(stageCounter()) == 0;
    } catch (NoSuchMethodException expected) {
      balanced = true;
    }
    check("neg.commit-conflict-rollback", refused && rolledBack && balanced,
        "refused=" + refused + " rolledBack=" + rolledBack + " balanced=" + balanced);
    isolate();
  }

  /** A self-loop indirection terminates: the cell is returned, never sealed. */
  private static void negSelfLoop() {
    isolate();
    Thunk loop = new Thunk(new ValBody("loop-body", con(31)).self);
    loop.publish(loop);
    CafRegistry.register("Loop.caf", loop);
    Object siteObj = bootstrapSite("u-loop", "Loop", "caf");
    Object got = legacyGet(siteObj, "u-loop", "Loop", "caf");
    boolean ok = got == loop && !CafBootstrap.isSealedForTest((java.lang.invoke.CallSite) siteObj);
    check("neg.self-loop", ok, "self-loop sealed or moved");
    isolate();
  }

  /** A settled universe refuses an unknown cell loudly (fail-closed). */
  private static void negMissingCell() {
    isolate();
    Object siteObj = bootstrapSite("u-ghost", "Ghost", "caf");
    boolean refused;
    try {
      legacyGet(siteObj, "u-ghost", "Ghost", "caf");
      refused = false;
    } catch (IllegalStateException expected) {
      refused = expected.getMessage() != null && expected.getMessage().contains("no CAF cell");
    }
    check("neg.missing-cell", refused, "unknown cell did not refuse");
    isolate();
  }

  /** Entry rejects a null or non-thunk cell instead of mis-entering. */
  private static void negEntryArgs() {
    isolate();
    boolean nullCell;
    try {
      CafEntryOps.entry(null, "null-root");
      nullCell = false;
    } catch (IllegalArgumentException expected) {
      nullCell = true;
    }
    boolean nonThunk;
    try {
      CafEntryOps.entry(con(32), "con-root");
      nonThunk = false;
    } catch (IllegalArgumentException expected) {
      nonThunk = true;
    }
    check("neg.entry-args", nullCell && nonThunk, "nullCell=" + nullCell + " nonThunk=" + nonThunk);
    isolate();
  }

  /** A forced non-action value faults loudly; the shape message is pinned. */
  private static void negGuardRefusesNonAction() {
    isolate();
    Con probe = con(33);
    Thunk cell = new Thunk(new ValBody("guardbad-body", probe).self);
    Outcome o = runRoot(CafEntryOps.entry(cell, "guardbad-root"), 64);
    boolean ok = o.status() == Abi.FAULT
        && o.fiber().faultMessage() != null
        && o.fiber().faultMessage().contains("CAF root evaluated to a non-action value");
    Outcome oNull = runRoot(
        CafEntryOps.entry(new Thunk(new ValBody("guardnull-body", null).self), "guardnull-root"),
        64);
    ok = ok && oNull.status() == Abi.FAULT
        && oNull.fiber().faultMessage() != null
        && oNull.fiber().faultMessage().contains("CAF root");
    check("neg.guard-refuses-non-action", ok, outcome(o) + " / " + outcome(oNull));
    isolate();
  }

  // ------------------------------------------------------------------- JMM

  /** A seal race publishes one value; every reader sees cell-or-value. */
  private static void jmmSealPublishedOnce() throws Exception {
    isolate();
    Con cv = con(41);
    Thunk cell = new Thunk(new ValBody("jmmpub-body", cv).self);
    CafRegistry.register("JmmPub.caf", cell);
    Object siteObj = bootstrapSite("u-jmm", "JmmPub", "caf");
    CafBootstrap.CafSite site = (CafBootstrap.CafSite) siteObj;
    int threads = 6;
    CountDownLatch go = new CountDownLatch(1);
    List<Thread> js = new ArrayList<>();
    List<Object> seen = Collections.synchronizedList(new ArrayList<>());
    AtomicReference<Throwable> err = new AtomicReference<>();
    for (int t = 0; t < threads; t++) {
      Thread j = new Thread(() -> {
        try {
          go.await();
          for (int i = 0; i < 300; i++) {
            seen.add(legacyGet(site, "u-jmm", "JmmPub", "caf"));
          }
        } catch (Throwable th) {
          err.compareAndSet(null, th);
        }
      });
      js.add(j);
      j.start();
    }
    go.countDown();
    cell.publish(cv);
    for (Thread j : js) {
      j.join(120000);
    }
    Object tail = legacyGet(site, "u-jmm", "JmmPub", "caf");
    boolean ok = err.get() == null && tail == cv;
    for (Object o : seen) {
      if (o != cell && o != cv) {
        ok = false;
        break;
      }
    }
    check("jmm.seal-published-once", ok,
        err.get() == null ? "tail=" + tail : String.valueOf(err.get()));
    isolate();
  }

  /** Reset returns every site to the slow path, visibly to all readers. */
  private static void jmmResetVisibility() {
    isolate();
    Con cv = con(42);
    CafRegistry.register("JmmReset.caf", cv);
    Object siteObj = bootstrapSite("u-jmm", "JmmReset", "caf");
    java.lang.invoke.CallSite site = (java.lang.invoke.CallSite) siteObj;
    boolean sealed = CafBootstrap.isSealedForTest(site);
    CafBootstrap.resetAll();
    boolean unsealed = !CafBootstrap.isSealedForTest(site);
    Object again = legacyGet(siteObj, "u-jmm", "JmmReset", "caf");
    boolean resealed = again == cv && CafBootstrap.isSealedForTest(site);
    check("jmm.reset-visibility", sealed && unsealed && resealed,
        "sealed=" + sealed + " unsealed=" + unsealed + " resealed=" + resealed);
    isolate();
  }

  /** After the batched fence, every reader observes the sealed constant. */
  private static void jmmFlushSealVisible() throws Exception {
    isolate();
    Con cv = con(43);
    Thunk cell = new Thunk(new ValBody("jmmflush-body", cv).self);
    CafRegistry.register("JmmFlush.caf", cell);
    Object siteObj = bootstrapSite("u-jmm", "JmmFlush", "caf");
    java.lang.invoke.CallSite site = (java.lang.invoke.CallSite) siteObj;
    cell.publish(cv);
    legacyGet(siteObj, "u-jmm", "JmmFlush", "caf");
    CafBootstrap.flushPendingSeals();
    Object a = invokeTarget(site);
    Object b = invokeTarget(site);
    check("jmm.flush-seal-visible", a == cv && b == cv, "not the sealed constant");
    isolate();
  }
}
