// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.ConstantCallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;

/**
 * Wave 29AL: zero-overhead link-time verified-leaf guard for {@code
 * $jvmDirect} FFI downcalls ({@code ffi-downcall-upcall:{unsafe-downcall,
 * foreignptr-finalize}}).
 *
 * <p>Covers the new {@link FfiDowncallBootstrap#bootstrapIsVerifiedLeaf}
 * site end to end without any native toolchain: the loader contract (the
 * bootstrap name is allowlisted and the descriptor is the exact FFI
 * descriptor the {@link Loader} accepts), the fail-closed classification
 * ({@link MallocOps#isVerifiedLeafPlan} answers {@code false} without
 * throwing for null, empty, and unresolvable pairs), the linkage shape (an
 * unknown symbol links a {@code ()boolean} {@link ConstantCallSite}
 * answering {@code false}, so the worker keeps the fully gated sequence),
 * and verdict parity with the plan path ({@link
 * MallocOps#resolveDowncallPlan} plus {@link MallocOps#planIsVerifiedLeaf}).
 */
public final class Wave29ALIndyLeafCheck {
  private Wave29ALIndyLeafCheck() {}

  private static int passed = 0;

  private static final String FFI_BOOTSTRAP_DESC =
      "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;";

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  public static void main(String[] args) throws Throwable {
    // A. Loader contract: name allowlisted, descriptor exact.
    check("allowlisted",
        FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapIsVerifiedLeaf"),
        "bootstrapIsVerifiedLeaf missing from ALLOWED_BOOTSTRAPS");
    check("plan-names-kept",
        FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapPlan1"),
        "existing plan bootstraps must stay allowlisted");
    check("descriptor",
        FfiDowncallBootstrap.BOOTSTRAP_DESC.equals(FFI_BOOTSTRAP_DESC),
        "unexpected BOOTSTRAP_DESC " + FfiDowncallBootstrap.BOOTSTRAP_DESC);

    // B. Fail-closed classification: never throws, always false here.
    check("null-symbol", !MallocOps.isVerifiedLeafPlan(null, "word32->word32"), "null symbol");
    check("null-sig", !MallocOps.isVerifiedLeafPlan("bench_transform", null), "null sig");
    check("empty-symbol", !MallocOps.isVerifiedLeafPlan("", "word32->word32"), "empty symbol");
    check("malformed-sig",
        !MallocOps.isVerifiedLeafPlan("bench_transform", "word32"),
        "malformed sig must be false");
    check("unknown-symbol",
        !MallocOps.isVerifiedLeafPlan("nosuchleaf29al", "word32->word32"),
        "unknown symbol must be false");
    check("plan-null", !MallocOps.planIsVerifiedLeaf(null), "null plan");

    // C. Linkage shape: an unknown symbol links a ()boolean
    // ConstantCallSite answering false (fully gated worker sequence).
    CallSite site =
        FfiDowncallBootstrap.bootstrapIsVerifiedLeaf(
            MethodHandles.lookup(),
            "nosuchleaf29al",
            MethodType.methodType(boolean.class),
            "word32->word32");
    check("site-kind", site instanceof ConstantCallSite, "got " + site.getClass());
    check("site-type",
        site.type().equals(MethodType.methodType(boolean.class)),
        "got " + site.type());
    boolean linked = (boolean) site.getTarget().invokeExact();
    check("site-value", !linked, "unknown symbol linked true");

    // D. Verdict parity with the plan path on the same pair.
    Object plan = MallocOps.resolveDowncallPlan("nosuchleaf29al", "word32->word32");
    boolean planLeaf = plan != null && MallocOps.planIsVerifiedLeaf(plan);
    check("parity",
        planLeaf == MallocOps.isVerifiedLeafPlan("nosuchleaf29al", "word32->word32"),
        "plan=" + plan + " planLeaf=" + planLeaf);

    System.out.println("Wave29ALIndyLeafCheck: " + passed + " checks passed");
  }
}
