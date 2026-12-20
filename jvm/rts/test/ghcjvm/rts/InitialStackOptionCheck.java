// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * INV-QUAL-007 triad for the explicit {@code -k<size>}/{@code -ki<size>}
 * initial-stack parse guard.
 *
 * <p>Regression (pre-fix): {@code +RTS -k0 -RTS} was accepted and stored
 * 0, aliasing the absent sentinel (GCFlags then reported the 128-word
 * default for an explicitly requested zero stack), {@code -k7} stored a
 * sub-word size the pinned {@code decodeSize(..., sizeof(W_), ...)}
 * range refuses, and oversized/wrapping sizes such as {@code -k17m}
 * were accepted unbounded for a fiber lane that eagerly allocates.
 * Positive (+): the exact bounds {@code -k8} (one 8-byte word),
 * {@code -k1w}, {@code -k16m}/{@code -k16777216} (16 MiB) and
 * {@code -ki4m} apply, last token wins, and {@code GHCRTS} applies
 * before command-line flags as pinned. Negative (-): zero, sub-word,
 * oversized, wrapping, empty and malformed explicit sizes refuse
 * fail-closed (pinned range diagnostic, exception is the
 * {@code RtsFlags.BadSize} carrier) leaving the prior value untouched,
 * while {@code -K}, {@code -kc} and {@code -kb} behaviour is unchanged.
 * GCFlags reflection is preserved: unset still reports the pinned
 * 128-word default and {@code words32(bytes)} for applied values.
 *
 * <p>Run: {@code timeout 120 java -cp <rts>:<rts-test>
 * ghcjvm.rts.InitialStackOptionCheck}.
 */
public final class InitialStackOptionCheck {
  private InitialStackOptionCheck() {}

  private static int checks;
  private static int failures;

  private static void eq(String name, long want, long got) {
    check(name, want == got, "want=" + want + " got=" + got);
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static List<String> parse(String... toks) {
    return RtsFlags.parse(List.of(toks));
  }

  private static boolean refused(String... toks) {
    try {
      parse(toks);
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
  }

  /** Range refusal diagnostic carried by the BadSize lane, or null. */
  private static String rangeDiagnostic(String... toks) {
    try {
      parse(toks);
      return null;
    } catch (RtsFlags.BadSize e) {
      return e.diagnostic;
    } catch (IllegalStateException e) {
      return "wrong-type: " + e.getMessage();
    }
  }

  public static void main(String[] args) {
    // Absent sentinel preserved: 0 raw bytes, pinned 128-word default.
    RtsFlags.resetForTest();
    eq("absent-initial-bytes", 0, RtsFlags.initialStkBytes());
    eq("absent-initial-words", 128, RtsFlags.gcInitialStkSizeWords());

    // Positive: exact lower bound (one word), word suffix, exact upper
    // bound (16 MiB) in suffix and plain spellings, and -ki4m.
    RtsFlags.resetForTest();
    parse("+RTS", "-k8", "-RTS");
    eq("pos-k8-bytes", 8, RtsFlags.initialStkBytes());
    eq("pos-k8-words", 1, RtsFlags.gcInitialStkSizeWords());
    RtsFlags.resetForTest();
    parse("+RTS", "-k1w", "-RTS");
    eq("pos-k1w-bytes", 8, RtsFlags.initialStkBytes());
    RtsFlags.resetForTest();
    parse("+RTS", "-ki8", "-RTS");
    eq("pos-ki8-bytes", 8, RtsFlags.initialStkBytes());
    RtsFlags.resetForTest();
    parse("+RTS", "-ki4m", "-RTS");
    eq("pos-ki4m-bytes", 4_194_304, RtsFlags.initialStkBytes());
    eq("pos-ki4m-words", 524_288, RtsFlags.gcInitialStkSizeWords());
    RtsFlags.resetForTest();
    parse("+RTS", "-k16m", "-RTS");
    eq("pos-k16m-bytes", 16_777_216, RtsFlags.initialStkBytes());
    eq("pos-k16m-words", 2_097_152, RtsFlags.gcInitialStkSizeWords());
    RtsFlags.resetForTest();
    parse("+RTS", "-k16777216", "-RTS");
    eq("pos-k16777216-bytes", 16_777_216, RtsFlags.initialStkBytes());

    // Positive: last token wins in both -k/-ki orders; the
    // --rts-flag carrier applies one flag with no bracket.
    RtsFlags.resetForTest();
    parse("+RTS", "-k8", "-ki4m", "-RTS");
    eq("pos-k-then-ki-last-wins", 4_194_304, RtsFlags.initialStkBytes());
    RtsFlags.resetForTest();
    parse("+RTS", "-ki4m", "-k8", "-RTS");
    eq("pos-ki-then-k-last-wins", 8, RtsFlags.initialStkBytes());
    RtsFlags.resetForTest();
    parse("--rts-flag", "-k8");
    eq("pos-carrier-k8", 8, RtsFlags.initialStkBytes());

    // Positive order: GHCRTS applies first, command line overrides it.
    RtsFlags.resetForTest();
    RtsFlags.applyEnv("-k8");
    eq("pos-ghcrts-k8", 8, RtsFlags.initialStkBytes());
    parse("+RTS", "-ki4m", "-RTS");
    eq("pos-cmdline-overrides-ghcrts", 4_194_304, RtsFlags.initialStkBytes());
    RtsFlags.resetForTest();
    RtsFlags.applyEnv("+RTS -ki4m -RTS");
    parse("+RTS", "-k8", "-RTS");
    eq("pos-cmdline-overrides-bracketed-ghcrts", 8, RtsFlags.initialStkBytes());

    // Regression: -k0/-k7 (and -ki spellings) refuse; the absent
    // sentinel and GCFlags default are not silently substituted.
    RtsFlags.resetForTest();
    check("reg-k0-refused", refused("+RTS", "-k0", "-RTS"), "accepted -k0");
    eq("reg-k0-bytes-still-absent", 0, RtsFlags.initialStkBytes());
    eq("reg-k0-words-still-default", 128, RtsFlags.gcInitialStkSizeWords());
    check("reg-ki0-refused", refused("+RTS", "-ki0", "-RTS"), "accepted -ki0");
    check("reg-k7-refused", refused("+RTS", "-k7", "-RTS"), "accepted -k7");
    check("reg-ki7-refused", refused("+RTS", "-ki7", "-RTS"), "accepted -ki7");
    check("reg-k0w-refused", refused("+RTS", "-k0w", "-RTS"), "accepted -k0w");
    check("reg-k-bare-refused", refused("+RTS", "-k", "-RTS"), "accepted bare -k");
    check("reg-ki-bare-refused", refused("+RTS", "-ki", "-RTS"), "accepted bare -ki");
    eq("reg-refusals-leave-absent", 0, RtsFlags.initialStkBytes());

    // Regression: pinned range diagnostic for out-of-range explicit
    // sizes (bare spells the same 0 < one-word range in pinned C).
    String wantDiagK0 = "error in RTS option -k0: size outside allowed range (8 - 16777216)";
    check("reg-k0-range-diagnostic", wantDiagK0.equals(rangeDiagnostic("+RTS", "-k0", "-RTS")),
        "diagnostic mismatch");
    String wantDiagBare = "error in RTS option -k: size outside allowed range (8 - 16777216)";
    check("reg-kbare-range-diag", wantDiagBare.equals(rangeDiagnostic("+RTS", "-k", "-RTS")),
        "diagnostic mismatch");

    // Negative: oversized (one byte / one suffix step over, and far
    // over) and wrapping/overflowing sizes refuse, prior value kept.
    RtsFlags.resetForTest();
    parse("+RTS", "-k8", "-RTS");
    check("neg-k16777217-refused", refused("+RTS", "-k16777217", "-RTS"), "accepted");
    check("neg-k17m-refused", refused("+RTS", "-k17m", "-RTS"), "accepted");
    check("neg-ki17m-refused", refused("+RTS", "-ki17m", "-RTS"), "accepted");
    check("neg-k1g-refused", refused("+RTS", "-k1g", "-RTS"), "accepted");
    check("neg-wrap-g-refused", refused("+RTS", "-k8589934592g", "-RTS"), "accepted");
    check("neg-wrap-m-refused", refused("+RTS", "-k9000000000000000000m", "-RTS"), "accepted");
    check("neg-overflow-digits-refused",
        refused("+RTS", "-k99999999999999999999999", "-RTS"), "accepted");
    eq("neg-oversized-unchanged", 8, RtsFlags.initialStkBytes());
    eq("neg-oversized-words-unchanged", 1, RtsFlags.gcInitialStkSizeWords());

    // Negative: malformed explicit sizes refuse, prior value kept.
    check("neg-kfoo-refused", refused("+RTS", "-kfoo", "-RTS"), "accepted");
    check("neg-kifoo-refused", refused("+RTS", "-kifoo", "-RTS"), "accepted");
    check("neg-k-neg-refused", refused("+RTS", "-k-8", "-RTS"), "accepted");
    check("neg-ki-neg-refused", refused("+RTS", "-ki-8", "-RTS"), "accepted");
    check("neg-k-badsuffix-refused", refused("+RTS", "-k8x", "-RTS"), "accepted");
    check("neg-k-decimal-refused", refused("+RTS", "-k1.5m", "-RTS"), "accepted");
    check("neg-carrier-k0-refused", refused("--rts-flag", "-k0"), "accepted");
    eq("neg-malformed-unchanged", 8, RtsFlags.initialStkBytes());

    // Negative: invalid GHCRTS values refuse on that lane too and do
    // not install a value the command line then has to override.
    RtsFlags.resetForTest();
    boolean envRefused = false;
    try {
      RtsFlags.applyEnv("-k0");
    } catch (IllegalStateException e) {
      envRefused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
    }
    check("neg-ghcrts-k0-refused", envRefused, "accepted GHCRTS -k0");
    eq("neg-ghcrts-k0-absent", 0, RtsFlags.initialStkBytes());

    // Unchanged lanes: -K (incl. -K0, stack004), -kc and -kb keep
    // their prior acceptance and defaults; only -k/-ki are guarded.
    RtsFlags.resetForTest();
    parse("+RTS", "-K0", "-kc0", "-kb0", "-RTS");
    eq("unchanged-K0-words", 0, RtsFlags.gcMaxStkSizeWords());
    eq("unchanged-kc0-words-default", 4096, RtsFlags.gcStkChunkSizeWords());
    eq("unchanged-kb0-words-default", 128, RtsFlags.gcStkChunkBufferSizeWords());
    eq("unchanged-k-lanes-absent", 0, RtsFlags.initialStkBytes());
    RtsFlags.resetForTest();
    parse("+RTS", "-K32m", "-kc1k", "-kb100", "-k4m", "-RTS");
    eq("unchanged-K32m-words", 4_194_304, RtsFlags.gcMaxStkSizeWords());
    eq("unchanged-kc1k-words", 128, RtsFlags.gcStkChunkSizeWords());
    eq("unchanged-kb100-words", 12, RtsFlags.gcStkChunkBufferSizeWords());
    eq("unchanged-k4m-words", 524_288, RtsFlags.gcInitialStkSizeWords());

    System.out.println("initial-stack-option-cases " + checks + " failures " + failures);
    if (failures > 0) {
      System.exit(1);
    }
  }
}
