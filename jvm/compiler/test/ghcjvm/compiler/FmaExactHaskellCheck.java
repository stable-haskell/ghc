// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.FmaExactHaskellBridge;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Source-prepared consumer of the actual compiled FmaExactVector.entry.
 *
 * <p>The oracle is the independent scalar-GHC launcher's 385 indexed rows,
 * not target output or the target's scalarSelector function. This class owns
 * its selector mapping and compares every vector lane observation exactly.
 * Producer-route adoption, Java typechecking and execution remain pending.
 */
public final class FmaExactHaskellCheck {
  private FmaExactHaskellCheck() {}

  private static final int SCALAR_OBSERVATIONS = 384;
  private static final int SCALAR_ROWS = 385;
  private static final int VECTOR_OBSERVATIONS = 8064;
  private static final int MAX_ORACLE_BYTES = 16_384;
  private static final long FLOAT_CANONICAL_NAN = 0x7fc00000L;
  private static final long DOUBLE_CANONICAL_NAN = 0x7ff8000000000000L;

  private record Shape(String name, int width, int lanes, int offset) {}

  // Independent Java contract. Do not obtain these values from target code.
  private static final List<Shape> SHAPES = List.of(
      new Shape("FloatX4", 0, 4, 0),
      new Shape("FloatX8", 0, 8, 768),
      new Shape("FloatX16", 0, 16, 2304),
      new Shape("DoubleX2", 1, 2, 5376),
      new Shape("DoubleX4", 1, 4, 5760),
      new Shape("DoubleX8", 1, 8, 6528));

  private record Probe(Shape shape, int variant, int baseRow, int lane,
      int observation, int scalarIndex) {}

  private record Request(boolean jstg, List<Path> inputs, Path oracle) {}

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError("FAIL " + message);
    }
  }

  private static long decimal(String text, String where) {
    try {
      long value = Long.parseLong(text);
      require(Long.toString(value).equals(text), where + " noncanonical decimal: " + text);
      return value;
    } catch (NumberFormatException bad) {
      throw new AssertionError("FAIL " + where + " invalid signed-64 decimal: " + text, bad);
    }
  }

  /** Validate the complete native oracle before compiling or executing a target. */
  private static long[] readOracle(Path path) throws IOException {
    byte[] bytes;
    try (var input = Files.newInputStream(path)) {
      bytes = input.readNBytes(MAX_ORACLE_BYTES + 1);
    }
    require(bytes.length <= MAX_ORACLE_BYTES, "oracle exceeds " + MAX_ORACLE_BYTES + " bytes");
    for (byte b : bytes) {
      require((b & 0x80) == 0, "oracle must be ASCII");
    }
    String[] lines = new String(bytes, StandardCharsets.US_ASCII).split("\n", -1);
    require(lines.length == SCALAR_ROWS + 1 && lines[SCALAR_ROWS].isEmpty(),
        "oracle must contain exactly 385 LF-terminated indexed rows");
    long[] values = new long[SCALAR_ROWS];
    for (int n = 0; n < SCALAR_ROWS; n++) {
      String where = path + " line " + (n + 1);
      String[] fields = lines[n].split(" ", -1);
      require(fields.length == 2, where + " must have exactly two single-space-separated columns");
      require(fields[0].equals(Integer.toString(n)), where + " index must be " + n);
      values[n] = decimal(fields[1], where);
    }
    for (int n = 0; n < 96; n++) {
      require(values[n] >= 0 && values[n] <= 0xffffffffL,
          "oracle Float bits at " + n + " must be zero-extended Word32");
    }
    for (int n = 192; n < SCALAR_OBSERVATIONS; n++) {
      require(values[n] == 0 || values[n] == 1, "oracle NaN flag at " + n + " must be 0 or 1");
    }
    // Check the native file's predeclared representation policy. These checks
    // neither replace its separately observed flags nor compute FMA outcomes.
    for (int n = 0; n < 192; n++) {
      long bits = values[n];
      boolean single = n < 96;
      boolean nan = single
          ? (bits & 0x7f800000L) == 0x7f800000L && (bits & 0x007fffffL) != 0
          : (bits & 0x7ff0000000000000L) == 0x7ff0000000000000L
              && (bits & 0x000fffffffffffffL) != 0;
      require(values[n + 192] == (nan ? 1 : 0),
          "oracle bits/NaN-flag disagreement at scalar " + n);
      require(!nan || bits == (single ? FLOAT_CANONICAL_NAN : DOUBLE_CANONICAL_NAN),
          "oracle noncanonical NaN bits at scalar " + n);
    }
    require(values[384] == -1, "oracle default row 384 must be -1");
    return values;
  }

  private static Probe probe(int n) {
    if (n < 0 || n >= VECTOR_OBSERVATIONS) {
      throw new IllegalArgumentException("not a vector observation selector: " + n);
    }
    for (Shape shape : SHAPES) {
      if (n >= shape.offset() && n < shape.offset() + 192 * shape.lanes()) {
        int k = n - shape.offset();
        int observation = k % 2;
        int t = k / 2;
        int lane = t % shape.lanes();
        int caseRow = t / shape.lanes();
        int baseRow = caseRow % 24;
        int variant = caseRow / 24;
        int scalarIndex = 192 * observation + 96 * shape.width() + 24 * variant
            + (baseRow + lane) % 24;
        return new Probe(shape, variant, baseRow, lane, observation, scalarIndex);
      }
    }
    throw new AssertionError("FAIL selector map has no shape for " + n);
  }

  private static Map<String, byte[]> jarEntries(Path path) throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(path.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var input = jar.getInputStream(entry)) {
            require(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
                "duplicate jar entry " + entry.getName());
          }
        }
      }
    }
    return files;
  }

  private static IllegalArgumentException usage() {
    return new IllegalArgumentException("usage: FmaExactHaskellCheck"
        + " --jstg FmaExactVector.jstg.json [HOME.jstg.json ...] NATIVE-SCALAR385.out"
        + " | --haskell PROGRAM.jar NATIVE-SCALAR385.out");
  }

  private static Request arguments(String[] args) {
    if (args.length < 3
        || !(args[0].equals("--jstg") || args[0].equals("--haskell"))
        || (args[0].equals("--haskell") && args.length != 3)) {
      throw usage();
    }
    for (int i = 1; i < args.length; i++) {
      if (args[i].isEmpty() || args[i].startsWith("-")) {
        throw usage();
      }
    }
    List<Path> inputs = new ArrayList<>();
    for (int i = 1; i < args.length - 1; i++) {
      inputs.add(Path.of(args[i]));
    }
    return new Request(args[0].equals("--jstg"), List.copyOf(inputs),
        Path.of(args[args.length - 1]));
  }

  private static void sweep(Info entry, long[] oracle) {
    try (FmaExactHaskellBridge bridge = new FmaExactHaskellBridge()) {
      long negative = bridge.run(entry, -1L);
      require(negative == oracle[384], "negative selector=-1 scalar=384 want=" + oracle[384]
          + " actual=" + negative);
      for (int n = 0; n <= VECTOR_OBSERVATIONS; n++) {
        Probe selected = n == VECTOR_OBSERVATIONS ? null : probe(n);
        int scalarIndex = selected == null ? 384 : selected.scalarIndex();
        long want = oracle[scalarIndex];
        long actual = bridge.run(entry, n);
        require(actual == want, "selector=" + n + " "
            + (selected == null ? "default" : selected)
            + " scalar=" + scalarIndex + " want=" + want + " actual=" + actual);
        // Only matched actual results are printed, exactly once. No PASS trailer.
        System.out.println(n + " " + actual);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    Request request = arguments(args);
    long[] oracle = readOracle(request.oracle());
    // Compile every supplied home document together; ordinary admission/link
    // refusal handles missing or inconsistent dependencies. No target map call.
    Map<String, byte[]> files = request.jstg()
        ? Main.compile(request.inputs()) : jarEntries(request.inputs().getFirst());
    Info entry = new Linker(files).link("FmaExactVector", "entry", 1,
        List.of("int"), List.of("int"));
    sweep(entry, oracle);
  }
}
