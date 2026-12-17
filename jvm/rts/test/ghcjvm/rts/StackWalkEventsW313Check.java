// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

/** W313 triad probe: short result lanes, causal depth overflow, null snapshot
 * roots, S0/speculation saturation, spark/counter/startup refusals. */
public final class StackWalkEventsW313Check {
  private StackWalkEventsW313Check() {}
  private static int failures;

  @FunctionalInterface
  private interface Leg { void run() throws Exception; }

  private static void leg(String name, Leg body) {
    try {
      body.run();
      System.out.println("ok " + name);
    } catch (Throwable t) {
      failures++;
      System.out.println("FAIL " + name + " :: " + t);
    }
  }

  private static void require(boolean cond, String detail) {
    if (!cond) throw new AssertionError(detail);
  }

  private static final class StubCode extends Code {
    @Override public int run(int label, Fiber fiber) { return Abi.RETURN; }
    @Override public Info info(int label) { throw new UnsupportedOperationException(); }
  }

  private static StackClone.Snapshot snapshot() throws Exception {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 12, true);
    fiber.pushInfo(Stop.frame(0, 1));
    Info generic = Info.block(new StubCode(), 0, Abi.RETURN_POINT, "w313-generic", 0, 0, 3, 1);
    require(fiber.reserve(3, 2), "reserve");
    fiber.pushW(10L); fiber.pushW(20L); fiber.pushW(30L);
    fiber.pushR(new Object());
    fiber.pushInfo(generic);
    return StackClone.snapshot(fiber);
  }

  private static boolean cloneFault(Leg body) {
    try { body.run(); return false; }
    catch (StackClone.CloneFailedException e) { return true; }
    catch (Exception e) { throw new AssertionError("wrong exception " + e, e); }
  }

  private static Fiber rootFiber(Scheduler s, String name) {
    Info entry = Info.block(new StubCode(), 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    return s.newRoot(0, 1000, 64, false, entry, false);
  }

  private static boolean snapshotFault(Leg body) {
    try { body.run(); return false; }
    catch (RootSnapshot.SnapshotFailedException e) { return true; }
    catch (Exception e) { throw new AssertionError("wrong exception " + e, e); }
  }

  public static void main(String[] args) {
    // Regression: short/null result lanes must fail closed as CloneFailed
    // before any bank is published (never partial AIOOBE publication).
    leg("reg-smallbitmap-short-lane", () -> {
      StackClone.Snapshot snap = snapshot();
      Fiber result = new Fiber(Abi.DEFAULT_FUEL, 32, true);
      result.w = new long[] {777L};
      require(cloneFault(() -> StackDecodeSmallBitmap.getSmallBitmap(result, snap, 0)), "no fault");
      require(result.w[0] == 777L, "w0 published before fault: " + result.w[0]);
    });
    leg("reg-walk-short-lane", () -> {
      StackClone.Snapshot snap = snapshot();
      Fiber result = new Fiber(Abi.DEFAULT_FUEL, 32, true);
      Object sentinel = new Object();
      result.r = new Object[] {sentinel};
      result.w = new long[] {888L};
      require(cloneFault(() -> StackDecodeWalk.advanceStackFrameLocation(result, snap, 0)), "no fault");
      require(result.r[0] == sentinel && result.w[0] == 888L, "banks published before fault");
    });
    // Regression: saturated causal depth must abort, not wrap past the limit.
    leg("reg-causal-depth-overflow", () -> {
      boolean wasOn = CausalJfrTelemetry.isEnabled();
      int wasMax = CausalJfrTelemetry.getMaxAllowedThunkDepth();
      try {
        StubCode stub = new StubCode();
        Info pinfo = Info.thunk(stub, 0, "w313-producer");
        Thunk t = new Thunk(pinfo);
        Fiber f = new Fiber(10000, 64, false);
        f.pushInfo(Stop.frame(0, 0));
        f.activeThunkUpdateDepth = Integer.MAX_VALUE;
        CausalJfrTelemetry.setEnabled(true);
        CausalJfrTelemetry.setMaxAllowedThunkDepth(4);
        int st = CausalJfrTelemetry.checkPreClaimDepth(f, t);
        require(st != Abi.CONTINUE, "overflow depth continued");
        require(f.raised != null && HsException.SPACE_LEAK.equals(f.raised.tag()), "no space-leak raise");
      } finally {
        CausalJfrTelemetry.setMaxAllowedThunkDepth(wasMax);
        CausalJfrTelemetry.setEnabled(wasOn);
      }
    });
    // Regression: enabled null claim/complete hooks are silent no-ops.
    leg("reg-causal-null-hooks", () -> {
      boolean wasOn = CausalJfrTelemetry.isEnabled();
      try {
        CausalJfrTelemetry.setEnabled(true);
        CausalJfrTelemetry.onPostClaimPush(null, null);
        CausalJfrTelemetry.completeForceAttribution(null,
            new CausalJfrTelemetry.ForceAttribution(true, 1L, 2L, 3));
        require(CausalJfrTelemetry.checkPreClaimDepth(null, null) == Abi.CONTINUE, "null fiber not continue");
      } finally { CausalJfrTelemetry.setEnabled(wasOn); }
    });
    // Regression: null STM watch / pending exception elements fail the
    // capture as SnapshotFailedException, never a bare NPE from List.copyOf.
    leg("reg-root-null-watch", () -> {
      Scheduler s = new Scheduler(1);
      s.attachProgram(new Linker(Map.of()));
      Fiber f = rootFiber(s, "w313-watch");
      f.stmWatchTokens = new ArrayList<>();
      f.stmWatchTokens.add(null);
      require(snapshotFault(() -> new RootSnapshot.Builder().addFiber(f).build()), "no snapshot fault");
    });
    leg("reg-root-null-pending", () -> {
      Scheduler s = new Scheduler(1);
      s.attachProgram(new Linker(Map.of()));
      Fiber f = rootFiber(s, "w313-pending");
      List<HsException> pend = new ArrayList<>();
      pend.add(null);
      require(snapshotFault(() ->
          new RootSnapshot.Builder().addFiber(f).pendingExceptions(f, pend).build()), "no snapshot fault");
    });
    // Regression: S0 borrow count saturates busy instead of wrapping.
    leg("reg-s0-activeops-saturate", () -> {
      long realm = S0ManagedSnapshotOps.openRealm();
      require(realm > 0, "realm");
      ByteArray src = new ByteArray(16, false);
      src.writeBytes(0, new byte[16]);
      long tok = S0ManagedSnapshotOps.captureInRealmV1(realm, src, 0, 16);
      require(tok > 0, "capture tok=" + tok);
      Field realmsF = S0ManagedSnapshotOps.class.getDeclaredField("REALMS");
      realmsF.setAccessible(true);
      Object realmObj = ((Map<?, ?>) realmsF.get(null)).get(realm);
      Field entryF = realmObj.getClass().getDeclaredField("entry");
      entryF.setAccessible(true);
      Object entry = entryF.get(realmObj);
      Field opsF = entry.getClass().getDeclaredField("activeOps");
      opsF.setAccessible(true);
      opsF.setInt(entry, Integer.MAX_VALUE);
      ByteArray dst = new ByteArray(16, false);
      int rc = S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 0, 16);
      require(rc == S0ManagedSnapshotOps.S0_BUSY, "rc=" + rc);
      require(opsF.getInt(entry) == Integer.MAX_VALUE, "activeOps wrapped");
    });
    // Regression: speculation counters saturate instead of wrapping negative.
    leg("reg-spec-counter-saturate", () -> {
      SpeculationProfiler.reset();
      String key = "w313-saturate";
      SpeculationProfiler.recordSuccess(key);
      Field sitesF = SpeculationProfiler.class.getDeclaredField("SITES");
      sitesF.setAccessible(true);
      Object site = ((Map<?, ?>) sitesF.get(null)).get(key);
      Field attF = site.getClass().getDeclaredField("attempts");
      attF.setAccessible(true);
      AtomicInteger attempts = (AtomicInteger) attF.get(site);
      attempts.set(Integer.MAX_VALUE);
      SpeculationProfiler.recordSuccess(key);
      require(attempts.get() == Integer.MAX_VALUE, "attempts wrapped to " + attempts.get());
      double rate = SpeculationProfiler.forceRate(key);
      require(rate >= 0.0d && rate <= 1.0d, "forceRate out of range " + rate);
      SpeculationProfiler.reset();
    });
    // Positive: valid bitmap/advance/root/s0/spark/counter legs.
    leg("pos-smallbitmap-valid", () -> {
      StackClone.Snapshot snap = snapshot();
      Fiber result = new Fiber(Abi.DEFAULT_FUEL, 32, true);
      StackDecodeSmallBitmap.getSmallBitmap(result, snap, 0);
      require(result.w[0] == 7L && result.w[1] == 4L, "bitmap=" + result.w[0] + "," + result.w[1]);
    });
    leg("pos-walk-advance-valid", () -> {
      StackClone.Snapshot snap = snapshot();
      Fiber result = new Fiber(Abi.DEFAULT_FUEL, 32, true);
      StackDecodeWalk.advanceStackFrameLocation(result, snap, 0);
      require(result.w[0] == 5L && result.w[1] == 1L && result.r[0] == snap, "advance banks");
    });
    leg("pos-root-valid", () -> {
      Scheduler s = new Scheduler(1);
      s.attachProgram(new Linker(Map.of()));
      Fiber f = rootFiber(s, "w313-valid");
      RootSnapshot snap = new RootSnapshot.Builder().addFiber(f).build();
      require(snap.fibers().size() == 1, "fibers=" + snap.fibers().size());
    });
    leg("pos-s0-and-spark-and-counters", () -> {
      long realm = S0ManagedSnapshotOps.openRealm();
      ByteArray src = new ByteArray(8, false);
      src.writeBytes(0, new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
      long tok = S0ManagedSnapshotOps.captureInRealmV1(realm, src, 0, 8);
      ByteArray dst = new ByteArray(8, false);
      require(tok > 0 && S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 0, 8) == 0, "s0 roundtrip");
      require(S0ManagedSnapshotOps.releaseV1(realm, tok) == 0, "s0 release");
      List<String> trace = new ArrayList<>();
      SparkPool pool = new SparkPool(2, trace);
      Info pinfo = Info.thunk(new StubCode(), 0, "w313-spark");
      Thunk t = new Thunk(pinfo);
      require(SparkPrimopOps.par(pool, 0, t) == 1L && SparkPrimopOps.numSparks(pool, 0) == 1L, "spark pending");
      require(SparkPrimopOps.getSpark(pool, 0).thunk == t, "spark payload");
      RtsCounters.bumpThrowToDirect();
      RtsCounters.bumpThrowToDirect();
      require(RtsCounters.reportJson().contains("\"throwToDirect\":2"), RtsCounters.reportJson());
    });
    // Negative: mid-frame advance, null result, bad caps/realms refuse cleanly;
    // a dud spark with a bad cap still returns 1 (pinned newSpark order).
    leg("neg-refusals", () -> {
      StackClone.Snapshot snap = snapshot();
      Fiber result = new Fiber(Abi.DEFAULT_FUEL, 32, true);
      require(cloneFault(() -> StackDecodeWalk.advanceStackFrameLocation(result, snap, 2)), "mid-frame");
      require(cloneFault(() -> StackDecodeSmallBitmap.getSmallBitmap(null, snap, 0)), "null result");
      require(cloneFault(() -> StackDecodeSmallBitmap.getSmallBitmap(result, snap, -1)), "negative offset");
      require(S0ManagedSnapshotOps.writebackV1(0, 1, null, 0, 0)
          == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_REALM, "s0 bad realm");
      require(S0ManagedSnapshotOps.releaseV1(-1, 1) == S0ManagedSnapshotOps.S0_RELEASE_BAD_REALM, "s0 neg realm");
      SparkPool pool = new SparkPool(2, new ArrayList<>());
      require(SparkPrimopOps.par(pool, -1, new Object()) == 1L, "dud bad cap returns 1");
      boolean named = false;
      try { SparkPrimopOps.numSparks(pool, -1); }
      catch (IndexOutOfBoundsException e) { named = String.valueOf(e.getMessage()).contains("numSparks#"); }
      require(named, "numSparks bad-cap refusal not named");
      boolean npe = false;
      try { StartupEvents.attachTimers(null); } catch (NullPointerException e) { npe = true; }
      require(npe, "startup null scheduler");
      require(Arrays.asList(StackDecodeWalk.getStackFields(snap)).size() == 1, "fields readable");
    });
    if (failures != 0) {
      System.out.println("StackWalkEventsW313Check FAIL " + failures);
      System.exit(1);
    }
    System.out.println("StackWalkEventsW313Check PASS");
  }
}
