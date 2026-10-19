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
 * phase 1b asserts the explicit signal pair's pure default and its loud
 * refusal without {@code -Dghcjvm.posi.lib}; phase 2 performs the one
 * ordered five-lane selection; phase 3 asserts every lane bound, the
 * preselected AND true, a reselect no-op, and that the five-lane selection
 * left the signal lanes pure (explicit-pair separation). With-lib signal
 * selection is covered by {@code PosixSignalNativeCheck}, not here.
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
    check("phase1.stdio-pure", !LibcStdioOps.isNativeProfile(), "already native");
    check("phase1.term-pure", !PosixTermOps.isNativeProfile(), "already native");
    check("phase1.iconv-pure", !IconvOps.isNativeProfile(), "already native");
    check("phase1.math-pure", !NativeMath.isNativeProfile(), "already native");
    check("phase1.preselected-false", !NativeBootstrap.isNativeSelected(), "already selected");
    check("phase1.signal-pure", !PosixSignalOps.isNativeProfile(), "already native");
    check("phase1.drain-pure", !SignalIngressDrain.isNativeProfile(), "already native");
    check("phase1.signal-preselected-false", !NativeBootstrap.isSignalSelected(),
        "already selected");

    // Phase 1b: explicit signal pair refuses loudly without the built lib.
    // This check's contract is the no-lib argv above; fail loudly if violated.
    String siglo = System.getProperty(PosixSignalOps.LIB_PROPERTY, "");
    check("phase1b.no-siglo-property", siglo.isEmpty(),
        "run without -Dghcjvm.posi.lib; with-lib selection is PosixSignalNativeCheck");
    String signalRefusal = null;
    try {
      NativeBootstrap.selectSignalNative();
    } catch (IllegalStateException e) {
      signalRefusal = String.valueOf(e);
    }
    check("phase1b.signal-select-refuses",
        signalRefusal != null
            && signalRefusal.contains("PosixSignalOps")
            && signalRefusal.contains(PosixSignalOps.LIB_PROPERTY),
        String.valueOf(signalRefusal));
    check("phase1b.signal-still-pure", !PosixSignalOps.isNativeProfile(), "bound on refusal");
    check("phase1b.drain-still-pure", !SignalIngressDrain.isNativeProfile(), "bound on refusal");
    check("phase1b.signal-preselected-still-false", !NativeBootstrap.isSignalSelected(),
        "selected on refusal");

    // Phase 2: the one ordered selection.
    try {
      NativeBootstrap.selectNative();
      check("phase2.select", true, "");
    } catch (Throwable t) {
      check("phase2.select", false, String.valueOf(t));
    }

    // Phase 3: every lane bound, preselected AND true, reselect a no-op.
    check("phase3.fd-native", PosixFdOps.isNativeProfile(), "not selected");
    check("phase3.stdio-native", LibcStdioOps.isNativeProfile(), "not selected");
    check("phase3.term-native", PosixTermOps.isNativeProfile(), "not selected");
    check("phase3.iconv-native", IconvOps.isNativeProfile(), "not selected");
    check("phase3.math-native", NativeMath.isNativeProfile(), "not selected");
    check("phase3.preselected", NativeBootstrap.isNativeSelected(), "AND is false");
    check("phase3.signal-still-pure", !PosixSignalOps.isNativeProfile(), "five-lane bound signal");
    check("phase3.drain-still-pure", !SignalIngressDrain.isNativeProfile(), "five-lane bound drain");
    check("phase3.signal-preselected-still-false", !NativeBootstrap.isSignalSelected(),
        "five-lane selected signal");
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
