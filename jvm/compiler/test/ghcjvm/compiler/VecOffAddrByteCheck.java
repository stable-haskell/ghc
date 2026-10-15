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
 * O0/O1 compiled vec-offaddr byte-exact comparison against the native oracle rows.
 *
 * <p>Normal-path routing only: JSTG documents go through the real {@link
 * Main#compile} and {@link Linker}, and the linked {@code Int# -> Int#}
 * entry runs arm-by-arm on an owned checking scheduler via {@link
 * VecOffAddrHaskellBridge}. The generated-JAR mode links a febuild program
 * jar instead. Every oracle row must match exactly; there are no UNDEF
 * rows. The vec-offaddr emitter/Spec/family registration is Main-owned and
 * pending, so this consumer is wired-unproven until that registration lands
 * and the native capture exists.
 *
 * <p>Per-byte discipline: each of the 240 arms of {@code
 * VecOffAddrByteEntry} returns exactly one destination or guard byte
 * (unsigned 0-255; row 240 pins the default arm at -1), so a short write,
 * a mis-scaled span, or a clobbered guard byte fails its own row instead
 * of hiding inside a checksum aggregate. The native oracle rows are
 * predeclared (scalar-model-qualified by the capture integrator) and are
 * frozen here before any JVM arm runs; this consumer never writes the
 * oracle and prints an oracle line only after the matching JVM result.
 */
public final class VecOffAddrByteCheck {
  private VecOffAddrByteCheck() {}

  /** 30 shapes x 8 byte probes plus the default arm pinned by the native main. */
  private static final int ROWS = 241;

  private static void require(boolean ok, String message) {
    if (!ok) throw new AssertionError(message);
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link("VecOffAddrByteEntry", "entry", 1,
        List.of("int"), List.of("int"));
  }

  private static Map<String, byte[]> jarEntries(Path program) throws Exception {
    Map<String, byte[]> entries = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var jarEntries = jar.entries();
      while (jarEntries.hasMoreElements()) {
        var jarEntry = jarEntries.nextElement();
        if (jarEntry.isDirectory()) continue;
        String name = jarEntry.getName();
        if (!name.endsWith(".class") && !name.endsWith(".link.json")) continue;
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
    // Freeze the predeclared oracle rows before any JVM arm executes.
    List<String> nativeRows = Files.readAllLines(nativeOutput);
    require(nativeRows.size() == ROWS, tag + ": native row count " + nativeRows.size());
    int count = 0;
    for (String line : nativeRows) {
      String[] parts = line.split(" ");
      require(parts.length == 2, tag + ": malformed oracle row: " + line);
      long arg = Long.parseLong(parts[0]);
      long expected = Long.parseLong(parts[1]);
      long actual = VecOffAddrHaskellBridge.run(entry, arg);
      if (actual != expected) {
        throw new AssertionError(tag + ": native/JVM mismatch: " + line + " got " + actual);
      }
      count++;
      // Identical output is earned only after every JVM result matches.
      System.out.println(line);
    }
    require(count == ROWS, tag + ": incomplete oracle corpus: " + count);
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      check(link(jarEntries(Path.of(args[1]))), Path.of(args[1]).getFileName().toString(),
          Path.of(args[2]));
      return;
    }
    if (args.length != 4 || !args[0].equals("--haskell")) {
      throw new IllegalArgumentException("usage: VecOffAddrByteCheck "
          + "--haskell O0.jstg.json O1.jstg.json native.out | --haskell program.jar native.out");
    }
    Path nativeOutput = Path.of(args[3]);
    for (Path document : List.of(Path.of(args[1]), Path.of(args[2]))) {
      checkDocument(document, nativeOutput);
    }
    System.out.println("vecoffaddr-byte PASS 241x2");
  }
}
