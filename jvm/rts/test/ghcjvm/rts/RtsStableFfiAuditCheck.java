// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code rts-stable-ffi-audit} INV-QUAL-007 check over the owned
 * {@code Stable*}/{@code Ffi*} surface (Goal 0005 lane; owns only
 * {@code StablePtrCells}, {@code StablePtrOps}, {@code StableTable},
 * {@code UnsafeFfiFastPath}, {@code FfiDowncallBootstrap} plus
 * {@code jvm/rts/test}).
 *
 * <p>Note [Stable FFI audit]: the one genuine defect this lane repairs is
 * the raw-word StablePtr store lane ({@code ghcjvm.allowUserFfi}): the
 * lifted (default-profile) stores refuse null and non-carrier values
 * through {@code refuseNullValue} + {@code StablePtrOps#requireCarrier},
 * but the raw-word early-return branch encoded every other value as
 * {@code 0L}, silently persisting a fabricated NULL word for a null or
 * mistyped guest value. The encoder now refuses those values loudly, so
 * both profiles fail closed on the same inputs; decoding of foreign (C
 * written) words is unchanged — unknown words still decode as pure
 * addresses, which is the documented native-pointer purpose of that lane.
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>regression: raw-word stores of null and of a non-word value
 *       refuse (pre-fix they silently wrote {@code 0L}).</li>
 *   <li>{@code +}: raw roundtrips (live carrier id, live-id Addr word),
 *       lifted install/write/load identity, the unsafe-fast eligibility
 *       gate (unsafe-only, exact shapes), and the indy scalar/boxed
 *       adapter classification.</li>
 *   <li>{@code -}: inert dereference, stale/cross-kind/read-only
 *       refusals, malformed indy sites, and every non-unsafe or
 *       non-exact fast-path shape stays on the plan path.</li>
 * </ul>
 *
 * <p>Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero. Run with
 * {@code --enable-native-access=ALL-UNNAMED} like the other RTS checks.
 */
public final class RtsStableFfiAuditCheck {
  private RtsStableFfiAuditCheck() {}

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

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        check(name, true, "");
        return;
      }
      check(name, false, "expected " + type.getSimpleName() + " got " + failure);
      return;
    }
    check(name, false, "expected " + type.getSimpleName() + " but nothing was thrown");
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regressionRawStoreRefuses();
    } catch (Throwable t) {
      check("audit-reg-ran", false, t.toString());
    }
    try {
      positiveRoundtrips();
    } catch (Throwable t) {
      check("audit-pos-ran", false, t.toString());
    }
    try {
      positiveGates();
    } catch (Throwable t) {
      check("audit-gate-ran", false, t.toString());
    }
    try {
      negativeLiftedRefusals();
    } catch (Throwable t) {
      check("audit-neg-ran", false, t.toString());
    }
    try {
      negativeGateRefusals();
    } catch (Throwable t) {
      check("audit-neg-gate-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("stable-ffi-audit-cases " + passed);
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static String savedAllowUserFfi() {
    return System.getProperty("ghcjvm.allowUserFfi");
  }

  private static void withAllowUserFfi(ThrowingRunnable body) throws Throwable {
    String saved = savedAllowUserFfi();
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      body.run();
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }

  // ---------------------------------------------------------- regression

  /**
   * See Note [Stable FFI audit]: raw-word stores must refuse null and
   * non-word values instead of persisting a fabricated {@code 0L}.
   */
  private static void regressionRawStoreRefuses() throws Throwable {
    withAllowUserFfi(() -> {
      ByteArray carrier = new ByteArray(32, true);
      expect("audit-reg-raw-array-null-refuses", IllegalStateException.class,
          () -> StablePtrCells.writeStablePtrArray(carrier, 0, null));
      expect("audit-reg-raw-array-junk-refuses", IllegalStateException.class,
          () -> StablePtrCells.writeStablePtrArray(carrier, 0, (Object) Integer.valueOf(7)));
      expect("audit-reg-raw-word8-null-refuses", IllegalStateException.class,
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(carrier, 0, null));
      expect("audit-reg-raw-word8-junk-refuses", IllegalStateException.class,
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(carrier, 8, (Object) "junk"));
    });
  }

  // ---------------------------------------------------------- positive

  private static void positiveRoundtrips() throws Throwable {
    // Lifted (default profile) identity roundtrip.
    ByteArray carrier = new ByteArray(32, true);
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr a = StableTable.RUNTIME.mkPtr("audit-a");
    try {
      StablePtrCells.installStablePtrCells(owner, Map.of(0L, (Object) a));
      check("audit-pos-lifted-identical", StablePtrCells.readStablePtrArray(carrier, 0) == a, "");
      check("audit-pos-eqptr",
          StablePtrOps.equal(a, StablePtrCells.readStablePtrArray(carrier, 0)) == 1L, "");
      check("audit-pos-deref", "audit-a".equals(StablePtrOps.deRef(a)), "");
    } finally {
      StableTable.RUNTIME.free(a.id);
    }
    // Raw roundtrips: a live carrier id and a live-id Addr word both
    // decode to the identical registered carrier.
    withAllowUserFfi(() -> {
      ByteArray raw = new ByteArray(32, true);
      StableTable.StablePtr c = StableTable.RUNTIME.mkPtr("audit-c");
      try {
        StablePtrCells.writeStablePtrArray(raw, 0, c);
        check("audit-pos-raw-carrier-identical",
            StablePtrCells.readStablePtrArray(raw, 0) == c, "");
        StablePtrCells.writeStablePtrArray(raw, 1, (Object) Addr.pure(c.id));
        check("audit-pos-raw-addr-identical",
            StablePtrCells.readStablePtrArray(raw, 1) == c, "");
      } finally {
        StableTable.RUNTIME.free(c.id);
      }
    });
  }

  private static void positiveGates() {
    // The unsafe-fast gate answers exactly the linked-row question: the
    // unsafe/exact legs agree with the pre-bound handle's presence, so the
    // leg holds on any host libc (linked or fail-closed unlinked).
    boolean absLinked = UnsafeFfiFastPath.preboundHandle("abs") != null;
    check("audit-pos-gate-abs-matches-link",
        UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", false, false)
            == absLinked,
        "");
    if (absLinked) {
      check("audit-pos-abs-fast", UnsafeFfiFastPath.absFast(-7) == 7, "");
    }
    // Indy adapter classification: integral lanes ride the scalar path,
    // wider/pointer shapes keep the boxed collector.
    check("audit-pos-shape-scalar2",
        "scalar-2".equals(FfiDowncallBootstrap.adapterShapeForTest(
            MethodType.methodType(long.class, long.class, long.class))),
        "");
    check("audit-pos-shape-boxed-wide",
        "boxed".equals(FfiDowncallBootstrap.adapterShapeForTest(
            MethodType.methodType(long.class, long.class, long.class, long.class,
                long.class, long.class))),
        "");
  }

  // ---------------------------------------------------------- negative

  private static void negativeLiftedRefusals() {
    // Zero bytes are copyable, but even a zero word conveys no authority.
    ByteArray carrier = new ByteArray(32, true);
    Object inert = StablePtrCells.readStablePtrArray(carrier, 0);
    expect("audit-neg-inert-dereference-refuses", IllegalStateException.class,
        () -> StablePtrOps.deRef(inert));
    // Null store refuses on the lifted profile.
    expect("audit-neg-null-store-refuses", IllegalStateException.class,
        () -> StablePtrCells.writeStablePtrArray(carrier, 0, null));
    // Stale-after-free loads refuse with cell context.
    NativeSegment owner = (NativeSegment) carrier.mutableContents().owner;
    StableTable.StablePtr s = StableTable.RUNTIME.mkPtr("audit-stale");
    StablePtrCells.installStablePtrCells(owner, Map.of(0L, (Object) s));
    StableTable.RUNTIME.free(s.id);
    expect("audit-neg-stale-refuses", IllegalStateException.class,
        () -> StablePtrCells.readStablePtrArray(carrier, 0));
    // Cross-kind: a lifted load range-overlapping an F-A2 cell refuses.
    try (NativeSegment fsrc = new NativeSegment(32);
        NativeSegment fdst = new NativeSegment(8)) {
      Addr.installPointerCells(fsrc, Map.of(0L, new Addr.PointerTarget(fdst, 0)));
      Addr base = fsrc.addr(0);
      expect("audit-neg-crosskind-refuses", IllegalStateException.class,
          () -> StablePtrCells.readStablePtrOffAddr(base, 0));
    }
    // Read-only owners refuse installs (bytes-untouched gets no FFM guard).
    // Borrowed read-only storage is never closed (close would refuse).
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[] {1, 0});
    expect("audit-neg-readonly-install-refuses", IllegalStateException.class,
        () -> StablePtrCells.installStablePtrCells(ro, Map.of()));
    // Offaddr stores route through the validated storeCell merge on every
    // profile, so null and non-carrier values refuse even raw.
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      expect("audit-neg-offaddr-null-refuses", IllegalStateException.class,
          () -> StablePtrCells.writeStablePtrOffAddr(base, 0, null));
      expect("audit-neg-offaddr-junk-refuses", IllegalStateException.class,
          () -> StablePtrCells.writeStablePtrOffAddr(base, 0, (Object) Long.valueOf(1)));
      expect("audit-neg-offaddrat-junk-refuses", IllegalStateException.class,
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 0, new Object()));
    }
    // Non-carrier values are not StablePtr carriers on any profile.
    expect("audit-neg-noncarrier-refuses", IllegalStateException.class,
        () -> StablePtrOps.deRef((Object) Integer.valueOf(3)));
  }

  private static void negativeGateRefusals() {
    // INV-FFI-002: safe/interruptible stay on the plan path; dynamic,
    // wrapper, unknown-symbol, and wrong-sig shapes are ineligible.
    check("audit-neg-gate-safe", !UnsafeFfiFastPath.isUnsafeFastEligible(
        "abs", "int32->int32", "safe", false, false), "");
    check("audit-neg-gate-interruptible", !UnsafeFfiFastPath.isUnsafeFastEligible(
        "abs", "int32->int32", "interruptible", false, false), "");
    check("audit-neg-gate-dynamic", !UnsafeFfiFastPath.isUnsafeFastEligible(
        "abs", "int32->int32", "unsafe", true, false), "");
    check("audit-neg-gate-wrapper", !UnsafeFfiFastPath.isUnsafeFastEligible(
        "abs", "int32->int32", "unsafe", false, true), "");
    check("audit-neg-gate-unknown", !UnsafeFfiFastPath.isUnsafeFastEligible(
        "nope", "int32->int32", "unsafe", false, false), "");
    check("audit-neg-gate-wrongsig", !UnsafeFfiFastPath.isUnsafeFastEligible(
        "abs", "int64->int64", "unsafe", false, false), "");
    check("audit-neg-gate-null", !UnsafeFfiFastPath.isUnsafeFastEligible(
        null, null, "unsafe", false, false), "");
    // Malformed indy sites link loud, never silent.
    expect("audit-neg-indy-malformed", IllegalArgumentException.class,
        () -> FfiDowncallBootstrap.bootstrapPlan0(
            null, null, MethodType.methodType(long.class), "sig"));
  }
}
