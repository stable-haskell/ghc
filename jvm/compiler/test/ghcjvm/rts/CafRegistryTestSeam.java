// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Test-only trampoline to the {@code CafRegistry} test seam (ADR 0016 E1.3,
 * EV-GOVERNANCE F2 verdict option: lives in the compiler-test tree so no
 * extra classpath wiring is needed; same package, no JPMS).
 *
 * <p>Contract (E1.3): call only under linking quiescence (no fibers running),
 * between links, never during a link or run. Each call gives the next link a
 * fresh registry. Production code must never reference this class.
 */
public final class CafRegistryTestSeam {
  private CafRegistryTestSeam() {
  }

  /** Replace the {@link CafRegistry#RUNTIME} cells with a fresh empty map. */
  public static void resetRuntimeForTest() {
    CafRegistry.RUNTIME.resetForTest();
  }
}
