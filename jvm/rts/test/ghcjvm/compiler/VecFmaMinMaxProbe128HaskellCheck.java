// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.VecFmaMinMaxProbe128HaskellBridge;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Probe128 transport proof: drives the real compiled {@code
 * VecFmaMinMaxProbe128Slice.probeEntry} ({@code Int# -> Int#}) over every
 * committed probe selector and exact-matches each observed scalar against the
 * expected bytes at the oracle path argument: the {@code "n value"} rows
 * captured natively from {@code VecFmaMinMaxProbe128ModelMain} (the pinned
 * probe scalar-model route over {@code
 * VecFmaMinMaxProbe128Model.modelProbeEntry}). Pinned AArch64 native-vector
 * lowering for these primops is HELD, so this consumer never reads
 * native-vector {@code VecFmaMinMaxProbe128Slice} output; the native-vector
 * differential stays a separately labeled PENDING leg, never a silent drop.
 *
 * <p>Status: narrow runnable path (W2PROBE, isolated single-owner BUILD
 * lane). The shared intake under test runs in a parallel window; this
 * consumer is authored for review and for capture once that intake lands.
 * On an unwired tree it REFUSES (see below); do not claim the compiled leg
 * runnable until the intake gate passes.
 * Integrator-owned shared-wiring dependency (this consumer runs only after
 * that intake): shared Spec/PrimopFamily registration for the two probe
 * names ({@code fmaddFloatX4#}, {@code minInt32X4#}), CodegenCtx
 * dispatch/ABI for the fused/minmax emitters, VecCarrier carriers,
 * general64 ({@code Int#} identity) result transport, the probe entry
 * module, and the probe oracle capture.
 *
 * <p>Link contract (narrow Slice IS the entry, no separate Entry module):
 * the flat probe index passes through to the probe case table unchanged, so
 * selector {@code n} observes exactly ModelMain row {@code n} (one case
 * table emits both the Slice and the Model by construction, so the
 * entry-side dispatch shape matches the ModelMain capture row for row).
 *
 * <p>Comparison is exact {@code long} equality with no normalization
 * boundary: the ModelMain row already is an {@code Int#} observation and
 * the entry transports it by identity, so a JVM {@code long} and the
 * expected decimal render the same value bit-for-bit. NaN lanes are
 * already folded to the canonical NaN by the shared obs-0 fold (exact)
 * and NaN counts ride obs-1 rows (classification-only); signed zeros are
 * exact. No assertion is weakened: every row must match exactly.
 * MINMAX-FP-001 is held (this probe has no FP min/max worker; the integer
 * min uses signed order per MINMAX-INT-001).
 *
 * <p>Coverage pinned by this consumer: probe cases 0-11 (fmaddFloatX4 c
 * 0..5 x obs 0..1) and 12-15 (minInt32X4 c 0..3, obs 0 only), plus the
 * committed default-arm probe at 16, i.e. exactly 17 selectors. The
 * expected bytes for all 17 rows are the pinned probe ModelMain capture.
 * This probe qualifies its selected rows ONLY: not the 601-row corpus, not
 * all 84 names, and not the native-vector differential (HELD; separately
 * labeled PENDING, never silently dropped). Selectors above 16 are out of
 * contract by entry construction.
 *
 * <p>Stdout contract: every verified row is echoed as {@code "n observed"},
 * reproducing the expected bytes exactly. There is deliberately no PASS
 * trailer: any mismatch fails LOUD inside the sweep instead.
 *
 * <p>Refusal contract: when the shared two-name Spec/PrimopFamily
 * registration is absent this consumer REFUSES (loud {@link AssertionError}
 * naming the missing intake). It never skips, never exits 0, and never
 * reports a pass on an unwired tree. The legacy Java registration
 * query was factored into the pure frozen catalog {@code
 * VecFmaMinMaxFrozenCatalog} when {@code jvm/compiler/} retired; the
 * removed {@code --jstg} mode refuses loudly (exit 2) and only
 * {@code --haskell PROGRAM.jar} remains.
 */
public final class VecFmaMinMaxProbe128HaskellCheck {
  private VecFmaMinMaxProbe128HaskellCheck() {}

  /** Frozen probe case count (vector cases 0-15; ModelMain adds row 16). */
  private static final int CASE_COUNT = 16;

  /** Narrow Slice IS the entry (no separate Entry module). */
  private static final String ENTRY_MODULE = "VecFmaMinMaxProbe128Slice";
  private static final String ENTRY_CLOSURE = "probeEntry";

  /** The two concrete probe names (both 128-bit, four lanes). */
  private static final List<String> PROBE_NAMES =
      List.of("fmaddFloatX4#", "minInt32X4#");

  /**
   * Intake gate: REFUSE (never skip) unless both probe names are present
   * in the shared Spec/PrimopFamily registration. The registration
   * query is the pure frozen catalog factored out of the retired
   * legacy Java compiler; names outside the two-name probe set must
   * stay refused (negative coverage exercised on every run).
   */
  private static void requireSharedRegistration() {
    require(!VecFmaMinMaxFrozenCatalog.supportedProbe128("fmaddFloatX8#")
            && !VecFmaMinMaxFrozenCatalog.supportedProbe128("fmaddFloatX4"),
        "frozen probe catalog admits out-of-family name");
    List<String> missing = new ArrayList<>();
    for (String name : PROBE_NAMES) {
      if (!VecFmaMinMaxFrozenCatalog.supportedProbe128(name)) {
        missing.add(name);
      }
    }
    if (!missing.isEmpty()) {
      throw new AssertionError("REFUSED vecprobe128 shared registration absent: missing "
          + missing.size() + "/2 (" + String.join(", ", missing) + ")"
          + " -- integrator-owned Spec/PrimopFamily registration, CodegenCtx dispatch/ABI,"
          + " VecCarrier carriers, and general64 result transport must land first;"
          + " this consumer runs after that intake, it never skips");
    }
  }

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError("FAIL " + message);
    }
  }

  private static long parseLong(String value, String where) {
    try {
      return Long.parseLong(value);
    } catch (NumberFormatException bad) {
      throw new AssertionError("FAIL " + where + " bad long: " + value + " (" + bad + ")");
    }
  }

  private static Map<String, byte[]> jarEntries(Path path) throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(path.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.isDirectory()) {
          continue;
        }
        try (var input = jar.getInputStream(entry)) {
          require(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
              "duplicate jar entry " + entry.getName());
        }
      }
    }
    return files;
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link(ENTRY_MODULE, ENTRY_CLOSURE, 1,
        List.of("int"), List.of("int"));
  }

  // Expected-bytes binding: probeOracle must be the pinned probe
  // VecFmaMinMaxProbe128ModelMain capture ("n value" rows 0..16), never
  // native-vector Slice output (HELD; native-vector-differential PENDING).
  private static void sweep(Info entry, Path probeOracle) throws Exception {
    List<String> lines = Files.readAllLines(probeOracle);
    require(lines.size() == CASE_COUNT + 1,
        "probe-oracle rows " + lines.size() + " != committed " + (CASE_COUNT + 1));
    try (VecFmaMinMaxProbe128HaskellBridge bridge = new VecFmaMinMaxProbe128HaskellBridge()) {
      for (int n = 0; n <= CASE_COUNT; n++) {
        String where = probeOracle + " line " + (n + 1);
        String[] cols = lines.get(n).split(" ", -1);
        require(cols.length == 2, where + " columns " + cols.length);
        require(parseLong(cols[0], where) == n, where + " index not " + n + ": " + cols[0]);
        long want = parseLong(cols[1], where);
        long observed = bridge.run(entry, n);
        require(observed == want,
            where + " case=" + n + " want=" + want + " observed=" + observed);
        System.out.println(n + " " + observed);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    // Pinned probe scalar-model capture from VecFmaMinMaxProbe128ModelMain
    // (see sweep binding note); never native-vector Slice output (HELD).
    Path probeOracle;
    if (args.length >= 1 && args[0].equals("--jstg")) {
      // Removed mode (negative refusal coverage): the legacy --jstg leg
      // compiled JSTG documents through the retired Java compiler
      // (jvm/compiler/, deleted). It refuses loudly here; the only
      // supported route is the Haskell-compiler PROGRAM.jar below.
      System.err.println("REFUSED VecFmaMinMaxProbe128HaskellCheck --jstg removed:"
          + " legacy Java compiler retired; use --haskell PROGRAM.jar PROBE_ORACLE.out");
      System.exit(2);
      return;
    } else if (args.length == 3 && args[0].equals("--haskell")) {
      requireSharedRegistration();
      files = jarEntries(Path.of(args[1]));
      probeOracle = Path.of(args[2]);
    } else {
      System.err.println("usage: VecFmaMinMaxProbe128HaskellCheck"
          + " --haskell PROGRAM.jar PROBE_ORACLE.out");
      System.exit(2);
      return;
    }
    sweep(link(files), probeOracle);
  }
}
