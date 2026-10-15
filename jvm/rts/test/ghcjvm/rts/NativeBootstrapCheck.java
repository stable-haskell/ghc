// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused native-bootstrap check (Goal 0028): the {@link NativeBootstrap}
 * pure-default, select, and idempotent-reselect contract in one fresh JVM.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <classes> ghcjvm.rts.NativeBootstrapCheck}. Exits nonzero on any
 * failure. The exact JVM argv is {@code java -Xmx1g
 * --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.rts.NativeBootstrapCheck} (no program arguments); the native-access
 * grant is required because phase 2 binds libc/libm through the Foreign
 * Function &amp; Memory API, whose fail-closed gates refuse without it.
 *
 * <p>Phases run in order in this single JVM: phase 1 asserts the pure default
 * (every lane unbound, {@link NativeBootstrap#isNativeSelected} false);
 * phase 2 performs the one ordered selection; phase 3 asserts every lane
 * bound, the preselected AND true, and a reselect no-op.
 */
public final class NativeBootstrapCheck {
  private NativeBootstrapCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] argv) {
    // Phase 1: pure default in a fresh JVM — nothing selected yet.
    check("phase1.fd-pure", !PosixFdOps.isNativeProfile(), "already native");
    check("phase1.term-pure", !PosixTermOps.isNativeProfile(), "already native");
    check("phase1.iconv-pure", !IconvOps.isNativeProfile(), "already native");
    check("phase1.math-pure", !NativeMath.isNativeProfile(), "already native");
    check("phase1.preselected-false", !NativeBootstrap.isNativeSelected(), "already selected");

    // Phase 2: the one ordered selection.
    try {
      NativeBootstrap.selectNative();
      check("phase2.select", true, "");
    } catch (Throwable t) {
      check("phase2.select", false, String.valueOf(t));
    }

    // Phase 3: every lane bound, preselected AND true, reselect a no-op.
    check("phase3.fd-native", PosixFdOps.isNativeProfile(), "not selected");
    check("phase3.term-native", PosixTermOps.isNativeProfile(), "not selected");
    check("phase3.iconv-native", IconvOps.isNativeProfile(), "not selected");
    check("phase3.math-native", NativeMath.isNativeProfile(), "not selected");
    check("phase3.preselected", NativeBootstrap.isNativeSelected(), "AND is false");
    try {
      NativeBootstrap.selectNative();
      check("phase3.reselect-idempotent", NativeBootstrap.isNativeSelected(),
          "unselected after reselect");
    } catch (Throwable t) {
      check("phase3.reselect-idempotent", false, String.valueOf(t));
    }

    System.out.println(
        "native-bootstrap-check: passed=" + passed + " failed=" + FAILURES.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failures: " + String.join(", ", FAILURES));
      System.exit(1);
    }
  }
}
