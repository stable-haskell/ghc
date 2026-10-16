// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.VecStructHaskellBridge;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Order-exact per-lane STRUCT comparison: every lane of every broadcast /
 * insert / pack / shuffle vector (dense 1848 rows plus the default probe)
 * against independent scalar expectations.
 *
 * <p>Normal-path routing only: a single self-contained JSTG document (the
 * {@code VecStructLaneEntry} module has no Slice import) goes through the
 * real {@link Main#compile} and {@link Linker}, and the linked {@code
 * Int# -> Int#} entry runs arm-by-arm on an owned checking scheduler via
 * {@link VecStructHaskellBridge}. The generated-JAR mode links a febuild
 * program jar instead. Every row must match exactly; there are no UNDEF
 * rows and no checksum aggregates.
 *
 * <p>Independent expectations: for input n=0 the lane values are closed
 * forms (broadcast 0, insert 0/1 at idx 3-or-last, pack lane index, shuffle
 * over (2i+1)%2N with float lanes as bit-exact binary32/64 of lane+0.5).
 * The check asserts native==model for every oracle row before running any
 * JVM arm (validating the capture against the scalar model), then JVM==native
 * per lane in order. The STRUCT+OffAddr shared wiring (both family
 * registrations, CodegenCtx dispatch, carriers) is integrator-owned; this
 * consumer runs after that intake and refuses loudly until it lands.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.VecStructLaneCheck --haskell O0.jstg.json O1.jstg.json
 * native.out} or {@code ... --haskell program.jar native.out}.
 */
public final class VecStructLaneCheck {
  private VecStructLaneCheck() {}

  /** Pinned KIND_NAMES order shared with VecStructLaneEntry. */
  private static final List<String> KIND_NAMES = List.of("Int8X16", "Int16X8", "Int32X4",
      "Int64X2", "Int8X32", "Int16X16", "Int32X8", "Int64X4", "Int8X64", "Int16X32",
      "Int32X16", "Int64X8", "Word8X16", "Word16X8", "Word32X4", "Word64X2", "Word8X32",
      "Word16X16", "Word32X8", "Word64X4", "Word8X64", "Word16X32", "Word32X16",
      "Word64X8", "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8");

  private static final int[] LANES = {16, 8, 4, 2, 32, 16, 8, 4, 64, 32, 16, 8, 16, 8, 4, 2,
      32, 16, 8, 4, 64, 32, 16, 8, 4, 2, 8, 4, 16, 8};

  private static final boolean[] IS_FLOAT = {false, false, false, false, false, false, false,
      false, false, false, false, false, false, false, false, false, false, false, false,
      false, false, false, false, false, true, true, true, true, true, true};

  private static final boolean[] IS_DOUBLE = {false, false, false, false, false, false, false,
      false, false, false, false, false, false, false, false, false, false, false, false,
      false, false, false, false, false, false, true, false, true, false, true};

  /** Dense bases for 4*N rows per shape; total 1848 plus the default row. */
  private static final int[] BASES = bases();
  private static final int VALID_ROWS = 1848;
  private static final int ROWS = 1849;
  private static final long DEFAULT_SEL = 1848L;

  private static int[] bases() {
    int[] out = new int[30];
    int acc = 0;
    for (int i = 0; i < 30; i++) {
      out[i] = acc;
      acc += 4 * LANES[i];
    }
    if (acc != VALID_ROWS) {
      throw new AssertionError("lane bases total " + acc);
    }
    return out;
  }

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError(message);
    }
  }

  /** Independent scalar model for n=0: exact lane value for one selector. */
  static long model(long sel) {
    if (sel == DEFAULT_SEL) {
      return -1L;
    }
    require(0 <= sel && sel < VALID_ROWS, "model selector " + sel);
    int shape = -1;
    for (int i = 0; i < 30; i++) {
      if (sel >= BASES[i] && sel < BASES[i] + 4L * LANES[i]) {
        shape = i;
        break;
      }
    }
    require(shape >= 0, "model shape for " + sel);
    int n = LANES[shape];
    long local = sel - BASES[shape];
    int variant = (int) (local / n);
    int lane = (int) (local % n);
    int idx = n > 3 ? 3 : n - 1;
    if (!IS_FLOAT[shape]) {
      return switch (variant) {
        case 0 -> 0L;
        case 1 -> lane == idx ? 1L : 0L;
        case 2 -> (long) lane;
        default -> {
          int mask = (2 * lane + 1) % (2 * n);
          yield mask < n ? 0L : (long) (mask - n);
        }
      };
    }
    // Float lanes as bit-exact binary32/64 of lane+0.5 (small exact values).
    float f = (float) lane + 0.5f;
    double d = (double) lane + 0.5;
    long pBits = IS_DOUBLE[shape] ? Double.doubleToLongBits(d)
        : Float.floatToIntBits(f) & 0xFFFF_FFFFL;
    long bBits = IS_DOUBLE[shape] ? Double.doubleToLongBits(0.5)
        : Float.floatToIntBits(0.5f) & 0xFFFF_FFFFL;
    long cBits = IS_DOUBLE[shape] ? Double.doubleToLongBits(1.5)
        : Float.floatToIntBits(1.5f) & 0xFFFF_FFFFL;
    return switch (variant) {
      case 0 -> bBits;
      case 1 -> lane == idx ? cBits : bBits;
      case 2 -> pBits;
      default -> {
        int mask = (2 * lane + 1) % (2 * n);
        if (mask < n) {
          yield bBits;
        }
        int src = mask - n;
        yield IS_DOUBLE[shape] ? Double.doubleToLongBits((double) src + 0.5)
            : Float.floatToIntBits((float) src + 0.5f) & 0xFFFF_FFFFL;
      }
    };
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link("VecStructLaneEntry", "entry", 1,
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
      require(selectors[i] == i, tag + ": oracle row " + i + " names selector "
          + selectors[i]);
      long want = model(selectors[i]);
      if (expected[i] != want) {
        throw new AssertionError(tag + ": oracle/model mismatch at selector "
            + selectors[i] + ": native " + expected[i] + " model " + want);
      }
    }
    int verified = 0;
    try (VecStructHaskellBridge bridge = new VecStructHaskellBridge()) {
      for (int i = 0; i < ROWS; i++) {
        long actual = bridge.run(entry, selectors[i]);
        if (actual != expected[i]) {
          throw new AssertionError(tag + ": native/JVM mismatch: " + nativeRows.get(i)
              + " got " + actual + " (selector " + selectors[i] + ")");
        }
        verified++;
        // Identical output is earned only after every JVM result matches.
        System.out.println(nativeRows.get(i));
      }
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
      throw new IllegalArgumentException("usage: VecStructLaneCheck "
          + "--haskell O0.jstg.json O1.jstg.json native.out | --haskell program.jar native.out");
    }
    Path nativeOutput = Path.of(args[3]);
    for (Path document : List.of(Path.of(args[1]), Path.of(args[2]))) {
      checkDocument(document, nativeOutput);
    }
    System.out.println("vecstruct-lane PASS 1849x2");
  }
}
