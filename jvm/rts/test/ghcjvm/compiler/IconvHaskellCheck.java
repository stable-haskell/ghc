// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.IconvHaskellBridge;
import ghcjvm.rts.Linker;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Compare the compiled Haskell iconv worker with its retained native rows.
 * Only {@code --haskell program.jar native.out} remains; the legacy
 * {@code --jstg} mode (the retired Java compiler) is retired
 * and refused.
 */
public final class IconvHaskellCheck {
  private IconvHaskellCheck() {}

  private static final List<String> ROWS = List.of(
      "complete.status", "complete.in-left", "complete.out-left",
      "complete.in-advanced", "complete.out-advanced", "complete.out-hex",
      "partial.status", "partial.in-left", "partial.out-left",
      "partial.in-advanced", "partial.out-advanced", "partial.out-hex",
      "invalid.status", "invalid.in-left", "invalid.out-left",
      "invalid.in-advanced", "invalid.out-advanced", "invalid.out-hex");

  private static List<String> nativeRows(Path file) throws IOException {
    List<String> rows = Files.readAllLines(file);
    if (rows.size() != ROWS.size()) {
      throw new AssertionError("native iconv corpus has " + rows.size() + " rows; expected 18");
    }
    for (int i = 0; i < ROWS.size(); i++) {
      if (!rows.get(i).startsWith(ROWS.get(i) + "=")) {
        throw new AssertionError("native iconv row " + i + " has wrong label: " + rows.get(i));
      }
    }
    return rows;
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link("IconvEntry", "$wconvertEntry", 10,
        List.of("int64", "addr", "addr", "addr", "addr", "addr", "addr", "word64", "word64"),
        List.of("word64", "word64", "word64", "int", "int"));
  }

  private static Map<String, byte[]> jarEntries(Path path) throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(path.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.isDirectory()) continue;
        String name = entry.getName();
        if (!name.endsWith(".class") && !name.endsWith(".link.json")) continue;
        try (var input = jar.getInputStream(entry)) {
          if (files.putIfAbsent(name, input.readAllBytes()) != null) {
            throw new AssertionError("duplicate program jar entry " + name);
          }
        }
      }
    }
    return files;
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    Path oracle;
    if (args.length == 3 && "--haskell".equals(args[0])) {
      files = jarEntries(Path.of(args[1]));
      oracle = Path.of(args[2]);
    } else if (args.length >= 1 && "--jstg".equals(args[0])) {
      throw new IllegalArgumentException("REFUSE iconv --jstg: legacy Java compiler"
          + " mode retired; use --haskell program.jar native.out");
    } else {
      throw new IllegalArgumentException("usage: IconvHaskellCheck"
          + " --haskell program.jar native.out");
    }

    List<String> expected = nativeRows(oracle);
    List<String> actual = IconvHaskellBridge.run(link(files));
    if (!actual.equals(expected)) {
      throw new AssertionError("compiled-Haskell/native iconv mismatch\nexpected="
          + expected + "\nactual=" + actual);
    }
    actual.forEach(System.out::println);
  }
}
