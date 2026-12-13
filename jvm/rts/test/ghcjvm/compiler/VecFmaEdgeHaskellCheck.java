// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.VecFmaEdgeHaskellBridge;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * FMA-edge transport proof: drives the real compiled {@code
 * VecFmaEdgeEntry.selectedEntry} ({@code Int# -> Int#}) over every committed
 * case selector and exact-matches each observed scalar against the oracle
 * bytes at the oracle path argument (the {@code "n value"} rows produced
 * on capture by the committed {@code VecFmaEdgeSliceNativeMain}).
 *
 * <p>Status: STAGED blocked-on-producer. The vector lowering route under
 * test runs in a parallel window; this consumer is authored for review and
 * for capture once that producer lands. Do not claim it runnable.
 *
 * <p>Entry ABI (mirrors {@code VecFmaEdgeEntry}; the argument is masked to 31
 * bits, then {@code w = n div 8} selects one of the 24 committed slice
 * workers and {@code sub = n mod 8} selects the in-worker {@code (c, obs)}
 * probe with {@code c = sub div 2}, {@code obs = sub mod 2}):
 * the flat case index passes through to {@code VecFmaEdgeSlice.entry}
 * unchanged, so selector {@code n} observes exactly oracle row {@code n}.
 *
 * <p>Comparison is exact {@code long} equality with no normalization
 * boundary: unlike the intdiv lane entry (which needs the {@code canonical} /
 * {@code normalizeJvmLane} mirror), the slice observation already is an
 * {@code Int#} and the entry transports it by identity, so a JVM {@code long}
 * and the oracle decimal render the same value bit-for-bit.
 *
 * <p>Coverage pinned by this consumer: all 24 workers (fmadd/fmsub/fnmadd/
 * fnmsub over FloatX4/X8/X16 and DoubleX2/X4/X8) x 4 edge classes x 2
 * observations (192 cases) plus the committed default-arm probe at 192, i.e.
 * exactly 193 selectors. Out of scope: the scalar-model leg ({@code
 * VecFmaEdgeModel} stays a GHC-side cross-check), and selectors above 192
 * (out of contract by entry construction).
 *
 * <p>CLI: only {@code --haskell PROGRAM.jar ORACLE.out} remains. The
 * legacy {@code --jstg} leg (compiling JSTG documents through the
 * retired Java compiler in {@code jvm/compiler/}) was removed with
 * that tree and now refuses loudly (exit 2, {@code REFUSED} on
 * stderr); no {@code jvm/compiler/} dependency remains.
 *
 * <p>Stdout contract: every verified row is echoed as {@code "n observed"},
 * reproducing the oracle bytes exactly (the reg-suite {@code haskell-diff}
 * leg byte-compares stdout against the native oracle with {@code undef:
 * null}). There is deliberately no PASS trailer: any mismatch fails LOUD
 * inside the sweep instead.
 */
public final class VecFmaEdgeHaskellCheck {
  private VecFmaEdgeHaskellCheck() {}

  /** Frozen {@code VecFmaEdgeSlice.caseCount}; the oracle adds the probe at 192. */
  private static final int CASE_COUNT = 192;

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
    return new Linker(files).link("VecFmaEdgeEntry", "selectedEntry", 1,
        List.of("int"), List.of("int"));
  }

  private static void sweep(Info entry, Path oracle) throws Exception {
    List<String> lines = Files.readAllLines(oracle);
    require(lines.size() == CASE_COUNT + 1,
        "oracle rows " + lines.size() + " != committed " + (CASE_COUNT + 1));
    try (VecFmaEdgeHaskellBridge bridge = new VecFmaEdgeHaskellBridge()) {
      for (int n = 0; n <= CASE_COUNT; n++) {
        String where = oracle + " line " + (n + 1);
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
    Path oracle;
    if (args.length >= 1 && args[0].equals("--jstg")) {
      // Removed mode (negative refusal coverage): the legacy --jstg leg
      // compiled JSTG documents through the retired Java compiler
      // (jvm/compiler/, deleted). It refuses loudly here; the only
      // supported route is the Haskell-compiler PROGRAM.jar below.
      System.err.println("REFUSED VecFmaEdgeHaskellCheck --jstg removed:"
          + " legacy Java compiler retired; use --haskell PROGRAM.jar ORACLE.out");
      System.exit(2);
      return;
    } else if (args.length == 3 && args[0].equals("--haskell")) {
      files = jarEntries(Path.of(args[1]));
      oracle = Path.of(args[2]);
    } else {
      System.err.println("usage: VecFmaEdgeHaskellCheck"
          + " --haskell PROGRAM.jar ORACLE.out");
      System.exit(2);
      return;
    }
    sweep(link(files), oracle);
  }
}
