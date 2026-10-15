// SPDX-License-Identifier: Apache-2.0
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * JVM-leg differential driver for the Goal 0024 SIMD-ARITH main grid
 * (coordinator heavy; reg_suite {@code haskell-diff} argv: {@code --haskell
 * <program.jar> <native.out>}).
 *
 * <p>Links {@code VecArithVector.entry} from the febuild program, drives it
 * over the full 0..402963 grid, and prints one {@code "<n> <dec|NaN>"} line
 * per valid triple (exactly 1680) for byte comparison against the native
 * scalar capture. Frozen edge policy ARITH-FP-EDGE-001 (see {@link
 * VecArithFormat}): non-NaN lanes are exact unsigned bit patterns; NaN
 * lanes compare classification-only.
 *
 * <p>The NaN token is computed by classifying the ACTUAL compiled-entry
 * result bits at the lane's element width ({@link VecArithFormat#formatLane}).
 * This driver NEVER calls the imported scalar {@code isNanEntry} to label
 * vector output: doing so would mask a finite/garbage vector result at a
 * scalar-expected NaN case. Operand/grid definitions are shared with the
 * scalar model; the output truth is never shared. No tolerances, no
 * normalization.
 */
public final class VecArithJvmDriver {
  private VecArithJvmDriver() {}

  static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError(message);
    }
  }

  /** Reads a febuild program jar ({@code .class} + {@code .link.json}). */
  public static Map<String, byte[]> loadProgram(Path program) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.getName().endsWith(".class") || entry.getName().endsWith(".link.json")) {
          try (var input = jar.getInputStream(entry)) {
            require(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
                "duplicate program entry " + entry.getName());
          }
        }
      }
    }
    return files;
  }

  /** Runs one closed {@code Int# -> Int#} entry on a fresh fiber. */
  public static long runEntry(Info entry, long arg) {
    Fiber fiber = new Fiber(100_000, 1000, true);
    require(fiber.reserve(0, 1), "cannot reserve STOP frame");
    fiber.pushInfo(Stop.frame(1, 0));
    fiber.w[0] = arg;
    fiber.next = entry;
    require(Dispatcher.run(fiber) == Abi.DONE, "compiled Haskell execution " + arg);
    require(fiber.faultMessage() == null, "compiled Haskell fault " + arg);
    return fiber.w[0];
  }

  /** Parses a native {@code "<n> <dec|NaN>"} oracle capture. */
  public static Map<Integer, String> parseNative(Path nativeOutput) throws Exception {
    Map<Integer, String> want = new HashMap<>();
    for (String line : Files.readAllLines(nativeOutput)) {
      String[] parts = line.trim().split(" ");
      require(parts.length == 2, "native line shape: " + line);
      int n = Integer.parseInt(parts[0]);
      require(!parts[1].isEmpty(), "native empty token: " + line);
      require(want.putIfAbsent(n, parts[1]) == null, "native duplicate line " + n);
    }
    return want;
  }

  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Linker linker = new Linker(loadProgram(program));
    Info entry = linker.link("VecArithVector", "entry", 1, List.of("int"), List.of("int"));
    Map<Integer, String> want = parseNative(nativeOutput);
    StringBuilder out = new StringBuilder();
    int lines = 0;
    for (int n = 0; n <= VecArithFormat.GRID_MAX; n++) {
      if (!VecArithFormat.validEntry(n)) {
        continue;
      }
      long bits = runEntry(entry, n);
      String got = VecArithFormat.formatLane(
          VecArithFormat.WCLASS[VecArithFormat.kindOf(n)], bits);
      String w = want.get(n);
      require(w != null, "native oracle lacks line " + n);
      if (w.equals("NaN")) {
        // Classification-only: the vector result must independently be NaN.
        require(got.equals("NaN"), "n=" + n + ": native NaN but JVM finite " + got);
      } else {
        require(got.equals(w), "n=" + n + ": native " + w + " but JVM " + got);
      }
      out.append(n).append(' ').append(got).append('\n');
      lines++;
    }
    require(lines == VecArithFormat.GRID_VALID, "grid lines " + lines);
    require(want.size() == lines, "native oracle has " + want.size() + " lines");
    System.out.print(out);
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    System.err.println("usage: VecArithJvmDriver --haskell <program.jar> <native.out>");
    System.exit(2);
  }
}
