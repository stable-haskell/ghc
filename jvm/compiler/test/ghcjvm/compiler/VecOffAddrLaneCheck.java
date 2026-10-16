// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.VecOffAddrHaskellBridge;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Order-exact per-lane OffAddr vector comparison: every lane of every
 * ordinary/As vector read (dense 924 rows plus the default probe) against
 * independent scalar expectations.
 *
 * <p>Normal-path routing only: a single self-contained JSTG document (the
 * {@code VecOffAddrLaneEntry} module) goes through the real {@link
 * Main#compile} and {@link Linker}, and the linked {@code Int# -> Int#}
 * entry runs arm-by-arm on an owned checking scheduler via {@link
 * VecOffAddrHaskellBridge}. The generated-JAR mode links a febuild program
 * jar instead. Every row must match exactly; there are no UNDEF rows and
 * no checksum aggregates.
 *
 * <p>Independent expectations: the shared raw-byte corpus (56 pinned bytes
 * plus the (i*37+seed)&amp;255 tail) decoded little-endian per lane and
 * canonicalized to the matching scalar width (sign/zero extension, float
 * bit-exact). Both views target the same bytes (As index N aliases
 * ordinary index 1), so the model is view-independent while the two legs
 * exercise different primops. The check asserts native==model for every
 * oracle row before running any JVM arm, then JVM==native per lane in
 * order. The OffAddr vector/shared wiring is integrator-owned; this
 * consumer runs after that intake and refuses loudly until it lands.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.VecOffAddrLaneCheck --haskell O0.jstg.json O1.jstg.json
 * native.out} or {@code ... --haskell program.jar native.out}.
 */
public final class VecOffAddrLaneCheck {
  private VecOffAddrLaneCheck() {}

  /** Pinned KIND_NAMES order shared with VecOffAddrLaneEntry. */
  private static final List<String> KIND_NAMES = List.of("Int8X16", "Int16X8", "Int32X4",
      "Int64X2", "Int8X32", "Int16X16", "Int32X8", "Int64X4", "Int8X64", "Int16X32",
      "Int32X16", "Int64X8", "Word8X16", "Word16X8", "Word32X4", "Word64X2", "Word8X32",
      "Word16X16", "Word32X8", "Word64X4", "Word8X64", "Word16X32", "Word32X16",
      "Word64X8", "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8");

  private static final int[] LANES = {16, 8, 4, 2, 32, 16, 8, 4, 64, 32, 16, 8, 16, 8, 4, 2,
      32, 16, 8, 4, 64, 32, 16, 8, 4, 2, 8, 4, 16, 8};

  /** Dense bases for 2*N rows per shape; total 924 plus the default row. */
  private static final int[] BASES = bases();
  private static final int VALID_ROWS = 924;
  private static final int ROWS = 925;
  private static final long DEFAULT_SEL = 924L;

  private static int[] bases() {
    int[] out = new int[30];
    int acc = 0;
    for (int i = 0; i < 30; i++) {
      out[i] = acc;
      acc += 2 * LANES[i];
    }
    if (acc != VALID_ROWS) {
      throw new AssertionError("lane bases total " + acc);
    }
    return out;
  }

  /** Shared raw-byte corpus, bytes 0-55 (same as the Haskell sourceByte). */
  private static final int[] CORPUS = {1, 0, 0, 0, 0, 0, 240, 127, 0, 0, 0, 0, 0, 0, 0,
      128, 1, 0, 128, 127, 0, 0, 0, 128, 69, 35, 193, 255, 0, 0, 0, 0, 188, 154, 120,
      86, 52, 18, 248, 255, 0, 0, 0, 0, 0, 0, 0, 128, 0, 0, 0, 0, 0, 0, 0, 0};

  static int sourceByte(long seed, long i) {
    int r = (int) (i % 64);
    if (r < 56) {
      return CORPUS[r];
    }
    return (int) ((i * 37 + seed) & 255);
  }

  private static int elemBytes(String elem) {
    return switch (elem) {
      case "Int8", "Word8" -> 1;
      case "Int16", "Word16" -> 2;
      case "Int32", "Word32", "Float" -> 4;
      case "Int64", "Word64", "Double" -> 8;
      default -> throw new AssertionError("element " + elem);
    };
  }

  private static long canon(String elem, long raw) {
    return switch (elem) {
      case "Int8" -> (long) (byte) raw;
      case "Word8" -> raw & 0xFFL;
      case "Int16" -> (long) (short) raw;
      case "Word16" -> raw & 0xFFFFL;
      case "Int32" -> (long) (int) raw;
      case "Word32" -> raw & 0xFFFF_FFFFL;
      case "Int64", "Word64", "Double" -> raw;
      case "Float" -> raw & 0xFFFF_FFFFL;
      default -> throw new AssertionError("element " + elem);
    };
  }

  /** Independent scalar model: exact lane value for one selector. */
  static long model(long sel) {
    if (sel == DEFAULT_SEL) {
      return -1L;
    }
    if (!(0 <= sel && sel < VALID_ROWS)) {
      throw new AssertionError("model selector " + sel);
    }
    int shape = -1;
    for (int i = 0; i < 30; i++) {
      if (sel >= BASES[i] && sel < BASES[i] + 2L * LANES[i]) {
        shape = i;
        break;
      }
    }
    if (shape < 0) {
      throw new AssertionError("model shape for " + sel);
    }
    int n = LANES[shape];
    long local = sel - BASES[shape];
    int lane = (int) (local % n);
    String name = KIND_NAMES.get(shape);
    String elem = name.substring(0, name.indexOf('X'));
    int s = elemBytes(elem);
    int b = n * s;
    long seed = (long) shape + 11L;
    long raw = 0L;
    for (int k = 0; k < s; k++) {
      raw |= ((long) sourceByte(seed, (long) b + (long) lane * s + k) & 0xFFL) << (k * 8);
    }
    return canon(elem, raw);
  }

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError(message);
    }
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link("VecOffAddrLaneEntry", "entry", 1,
        List.of("int"), List.of("int"));
  }

  private static Map<String, byte[]> jarEntries(Path program) throws Exception {
    Map<String, byte[]> entries = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var jarEntries = jar.entries();
      while (jarEntries.hasMoreElements()) {
        var jarEntry = jarEntries.nextElement();
        if (jarEntry.isDirectory()) {
          continue;
        }
        String name = jarEntry.getName();
        if (!name.endsWith(".class") && !name.endsWith(".link.json")) {
          continue;
        }
        try (var input = jar.getInputStream(jarEntry)) {
          if (entries.putIfAbsent(name, input.readAllBytes()) != null) {
            throw new AssertionError("duplicate program jar entry " + name);
          }
        }
      }
    }
    return entries;
  }

  private static void checkDocument(Path document, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = Main.compile(List.of(document));
    check(link(files), document.getFileName().toString(), nativeOutput);
  }

  private static void check(Info entry, String tag, Path nativeOutput) throws Exception {
    // Freeze the oracle and validate it against the independent scalar model
    // before any JVM arm executes; this consumer never writes the oracle.
    List<String> nativeRows = Files.readAllLines(nativeOutput);
    require(nativeRows.size() == ROWS, tag + ": native row count " + nativeRows.size());
    long[] selectors = new long[ROWS];
    long[] expected = new long[ROWS];
    for (int i = 0; i < ROWS; i++) {
      String line = nativeRows.get(i);
      String[] parts = line.split(" ");
      require(parts.length == 2, tag + ": malformed oracle row: " + line);
      selectors[i] = Long.parseLong(parts[0]);
      expected[i] = Long.parseLong(parts[1]);
      require(selectors[i] == i,
          tag + ": oracle row " + i + " names selector " + selectors[i]);
      long want = model(selectors[i]);
      if (expected[i] != want) {
        throw new AssertionError(tag + ": oracle/model mismatch at selector "
            + selectors[i] + ": native " + expected[i] + " model " + want);
      }
    }
    int verified = 0;
    for (int i = 0; i < ROWS; i++) {
      long actual = VecOffAddrHaskellBridge.run(entry, selectors[i]);
      if (actual != expected[i]) {
        throw new AssertionError(tag + ": native/JVM mismatch: " + nativeRows.get(i)
            + " got " + actual + " (selector " + selectors[i] + ")");
      }
      verified++;
      // Identical output is earned only after every JVM result matches.
      System.out.println(nativeRows.get(i));
    }
    require(verified == ROWS, tag + ": verified " + verified + " != " + ROWS);
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      check(link(jarEntries(Path.of(args[1]))), Path.of(args[1]).getFileName().toString(),
          Path.of(args[2]));
      return;
    }
    if (args.length != 4 || !args[0].equals("--haskell")) {
      throw new IllegalArgumentException("usage: VecOffAddrLaneCheck "
          + "--haskell O0.jstg.json O1.jstg.json native.out | --haskell program.jar native.out");
    }
    Path nativeOutput = Path.of(args[3]);
    for (Path document : List.of(Path.of(args[1]), Path.of(args[2]))) {
      checkDocument(document, nativeOutput);
    }
    System.out.println("vecoffaddr-lane PASS 925x2");
  }
}
