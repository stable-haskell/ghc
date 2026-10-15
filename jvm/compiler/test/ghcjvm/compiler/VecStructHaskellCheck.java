// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.VecStructHaskellBridge;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * O0/O1 compiled vecstruct entry comparison against the native oracle rows.
 *
 * <p>This is the recovered emitter consumer for the committed VecStruct
 * fixtures: the {@code --haskell} consumer {@code VecStructEntry.hs} names
 * (there as {@code VecStructEmitCheck --haskell}), now authored as this check
 * plus {@link VecStructHaskellBridge}. Normal-path routing only: JSTG
 * documents go through the real {@link Main#compile} and {@link Linker}, and
 * the linked {@code Int# -> Int#} entry runs arm-by-arm on an owned checking
 * scheduler via the bridge. The generated-JAR mode links a febuild program
 * jar instead. Every one of the 248 oracle rows (8 inputs x 31 arms: the 30
 * kind observers plus the combined entry, {@code sel = input * 31 + k}) must
 * match exactly; there are no UNDEF rows and no checksum aggregates hiding a
 * short lane. All 150 primop sites execute through the real compiled path,
 * including the 64-wide inline shapes consumed here to small results.
 *
 * <p>REFUSE, not skip: this consumer injects no Specs, skips nothing, and
 * edits no oracle. An unregistered STRUCT program refuses at compile or link
 * and fails here explicitly with the registration-missing diagnostic; every
 * row either matches or fails.
 *
 * <p>Shared-wiring dependency (integrator-owned): STRUCT Spec/PrimopFamily
 * registration (the 150 broadcast/pack/unpack/insert/shuffle names),
 * CodegenCtx dispatch/ABI, carriers, and general64 result transport. This
 * consumer runs after that intake and is wired-unproven until the
 * registration lands and the native capture exists.
 *
 * <p>Bounce coverage is preserved, not duplicated: {@code VecStructBounce.hs}
 * stays parked unexecuted in the fixtures (its JVM half needs coordinator
 * {@code fork#} lowering plus a scheduler-driving runner); this consumer
 * covers the 248 entry rows. STRUCT only: no OffAddr primop handling here and
 * no regcase edits.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.VecStructHaskellCheck --haskell O0.jstg.json O1.jstg.json
 * native.out} or {@code ... --haskell program.jar native.out} (byte-exact
 * stdout for the reg_suite haskell-diff leg).
 */
public final class VecStructHaskellCheck {
  private VecStructHaskellCheck() {}

  /** Pinned observer order shared by VecStructNativeMain and VecStructEntry. */
  private static final List<String> KIND_NAMES = List.of("Int8X16", "Int16X8", "Int32X4",
      "Int64X2", "Int8X32", "Int16X16", "Int32X8", "Int64X4", "Int8X64", "Int16X32",
      "Int32X16", "Int64X8", "Word8X16", "Word16X8", "Word32X4", "Word64X2", "Word8X32",
      "Word16X16", "Word32X8", "Word64X4", "Word8X64", "Word16X32", "Word32X16",
      "Word64X8", "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8");

  private static final int INPUTS = 8;
  private static final int ARMS = 31;
  private static final int ROWS = INPUTS * ARMS;
  private static final int LINES_PER_INPUT = 32;
  private static final int NATIVE_LINES = INPUTS * LINES_PER_INPUT;

  private record Row(long selector, long expected, String label) {}

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError(message);
    }
  }

  private static Map<String, byte[]> compile(Path document) throws Exception {
    try {
      return Main.compile(List.of(document));
    } catch (Json.Refused | Codegen.Failure | Admission.Inconsistent e) {
      throw new AssertionError("FAIL " + document.getFileName()
          + ": vecstruct entry refused at compile;"
          + " STRUCT Spec/family/Codegen registration missing: " + e.getMessage(), e);
    }
  }

  private static Info link(Map<String, byte[]> files, String origin) throws Exception {
    try {
      return new Linker(files).link("VecStructEntry", "entry", 1,
          List.of("int"), List.of("int"));
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      throw new AssertionError("FAIL " + origin
          + ": vecstruct entry refused at link;"
          + " STRUCT Spec/family/Codegen registration missing: " + e.getMessage(), e);
    }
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

  /** Freezes the 248 oracle rows before any JVM arm executes. */
  private static List<Row> freezeOracle(List<String> nativeLines, String tag) {
    require(nativeLines.size() == NATIVE_LINES,
        tag + ": native line count " + nativeLines.size() + " != " + NATIVE_LINES);
    List<Row> rows = new ArrayList<>(ROWS);
    for (int n = 0; n < INPUTS; n++) {
      int base = n * LINES_PER_INPUT;
      require(nativeLines.get(base).equals("input " + n),
          tag + ": header line " + base + ": " + nativeLines.get(base));
      for (int k = 0; k < KIND_NAMES.size(); k++) {
        String line = nativeLines.get(base + 1 + k);
        String prefix = KIND_NAMES.get(k) + " ";
        require(line.startsWith(prefix), tag + ": kind line " + (base + 1 + k) + ": " + line);
        rows.add(new Row((long) n * ARMS + k, Long.parseLong(line.substring(prefix.length())),
            line));
      }
      String entryLine = nativeLines.get(base + 1 + KIND_NAMES.size());
      require(entryLine.startsWith("entry "),
          tag + ": entry line " + (base + 1 + KIND_NAMES.size()) + ": " + entryLine);
      rows.add(new Row((long) n * ARMS + KIND_NAMES.size(),
          Long.parseLong(entryLine.substring("entry ".length())), entryLine));
    }
    require(rows.size() == ROWS, tag + ": oracle rows " + rows.size() + " != " + ROWS);
    return List.copyOf(rows);
  }

  private static void sweep(Info entry, String tag, Path nativeOutput) throws Exception {
    List<String> nativeLines = Files.readAllLines(nativeOutput);
    List<Row> rows = freezeOracle(nativeLines, tag);
    int verified = 0;
    try (VecStructHaskellBridge bridge = new VecStructHaskellBridge()) {
      for (int n = 0; n < INPUTS; n++) {
        int base = n * LINES_PER_INPUT;
        System.out.println(nativeLines.get(base));
        for (int k = 0; k < ARMS; k++) {
          Row row = rows.get(n * ARMS + k);
          long actual = bridge.run(entry, row.selector());
          if (actual != row.expected()) {
            throw new AssertionError(tag + ": native/JVM mismatch: " + row.label() + " got "
                + actual + " (selector " + row.selector() + ")");
          }
          verified++;
          // Identical output is earned only after every JVM result matches.
          System.out.println(nativeLines.get(base + 1 + k));
        }
      }
    }
    require(verified == ROWS, tag + ": verified " + verified + " != " + ROWS);
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      Path program = Path.of(args[1]);
      String tag = program.getFileName().toString();
      sweep(link(jarEntries(program), tag), tag, Path.of(args[2]));
      return;
    }
    if (args.length != 4 || !args[0].equals("--haskell")) {
      throw new IllegalArgumentException("usage: VecStructHaskellCheck "
          + "--haskell O0.jstg.json O1.jstg.json native.out | --haskell program.jar native.out");
    }
    Path nativeOutput = Path.of(args[3]);
    for (Path document : List.of(Path.of(args[1]), Path.of(args[2]))) {
      String tag = document.getFileName().toString();
      sweep(link(compile(document), tag), tag, nativeOutput);
    }
    System.out.println("vecstruct-haskell PASS 248x2");
  }
}
