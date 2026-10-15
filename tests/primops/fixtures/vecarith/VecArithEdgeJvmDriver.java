// SPDX-License-Identifier: Apache-2.0
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * JVM-leg differential driver for the Goal 0024 SIMD-ARITH focused edge
 * program (coordinator heavy; reg_suite {@code haskell-diff} argv: {@code
 * --haskell <program.jar> <native.out>}).
 *
 * <p>Links {@code VecArithEdgeVector.edgeEntry} (selector-rotated
 * mixed-lane floating divide: every FP-kind tier traverses the full
 * 10-case corpus across its 10 selector observations, so every width
 * sees +/-0, quiet/signaling NaN, +/-subnormal, +/-infinity and normal
 * patterns) and {@code VecArithEdgeVector.bounceEntry} (one arithmetic
 * vector live across an opaque call boundary before observation) from
 * the edge febuild program, and prints 840 {@code "<n> <dec|NaN>"}
 * lines (420 edge + 420 bounce) for byte comparison against the edge
 * native capture. Frozen edge policy ARITH-FP-EDGE-001 (see {@link
 * VecArithFormat}).
 *
 * <p>Same output-truth discipline as {@link VecArithJvmDriver}: the NaN
 * token classifies the ACTUAL compiled-entry result bits per element
 * width, never the imported scalar {@code isNanEntry}; finite results are
 * exact unsigned bit patterns. No tolerances, no normalization.
 */
public final class VecArithEdgeJvmDriver {
  private VecArithEdgeJvmDriver() {}

  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Linker linker = new Linker(VecArithJvmDriver.loadProgram(program));
    Info edge = linker.link("VecArithEdgeVector", "edgeEntry", 1, List.of("int"), List.of("int"));
    Info bounce =
        linker.link("VecArithEdgeVector", "bounceEntry", 1, List.of("int"), List.of("int"));
    Map<Integer, String> want = VecArithJvmDriver.parseNative(nativeOutput);
    StringBuilder out = new StringBuilder();
    int lines = 0;
    for (int n = 0; n <= VecArithFormat.EDGE_MAX; n++) {
      if (!VecArithFormat.validEdge(n)) {
        continue;
      }
      long bits = VecArithJvmDriver.runEntry(edge, n);
      String got = VecArithFormat.formatEdgeLane(VecArithFormat.edgeTierOf(n), bits);
      lines = emit(want, out, lines, n, got);
    }
    for (int m = VecArithFormat.BOUNCE_BASE; m <= VecArithFormat.BOUNCE_MAX; m++) {
      if (!VecArithFormat.validBounce(m)) {
        continue;
      }
      long bits = VecArithJvmDriver.runEntry(bounce, m);
      String got =
          VecArithFormat.formatEdgeLane(VecArithFormat.edgeTierOf(m - VecArithFormat.BOUNCE_BASE),
              bits);
      lines = emit(want, out, lines, m, got);
    }
    VecArithJvmDriver.require(lines == 2 * VecArithFormat.EDGE_VALID_EACH, "grid lines " + lines);
    VecArithJvmDriver.require(want.size() == lines, "native oracle has " + want.size() + " lines");
    System.out.print(out);
  }

  private static int emit(
      Map<Integer, String> want, StringBuilder out, int lines, int n, String got) {
    String w = want.get(n);
    VecArithJvmDriver.require(w != null, "native oracle lacks line " + n);
    if (w.equals("NaN")) {
      VecArithJvmDriver.require(got.equals("NaN"), "n=" + n + ": native NaN but JVM finite " + got);
    } else {
      VecArithJvmDriver.require(got.equals(w), "n=" + n + ": native " + w + " but JVM " + got);
    }
    out.append(n).append(' ').append(got).append('\n');
    return lines + 1;
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    System.err.println("usage: VecArithEdgeJvmDriver --haskell <program.jar> <native.out>");
    System.exit(2);
  }
}
