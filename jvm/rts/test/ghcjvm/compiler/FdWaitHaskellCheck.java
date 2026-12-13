// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.FdWaitHaskellBridge;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Compiled fd-wait leaf comparison against the retained native rows.
 * Only {@code --haskell program.jar native.out} remains; the legacy
 * JSTG-document mode (the retired Java compiler) is retired
 * and refused.
 */
public final class FdWaitHaskellCheck {
  private FdWaitHaskellCheck() {}

  private static final List<String> EXPECTED = List.of(
      "0 1", "1 0", "2 987654321", "3 103", "4 204", "5 42", "6 8", "7 987654321", "8 6");

  private static List<String> runJar(Path program) throws Exception {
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
    Info entry = new Linker(entries).link("FdWaitEntry", "entry", 1,
        List.of("int"), List.of("int"));
    return FdWaitHaskellBridge.run(entry);
  }

  private static void checkNativeRows(Path nativeOutput) throws Exception {
    List<String> nativeRows = Files.readAllLines(nativeOutput);
    if (!nativeRows.equals(EXPECTED)) {
      throw new AssertionError("native corpus differs from the retained 3-row contract: "
          + nativeRows);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      checkNativeRows(Path.of(args[2]));
      List<String> actual = runJar(Path.of(args[1]));
      if (!actual.equals(EXPECTED)) {
        throw new AssertionError("compiled program jar differs from the retained 3-row contract: "
            + actual);
      }
      actual.forEach(System.out::println);
      return;
    }
    if (args.length == 4 && args[0].equals("--haskell")) {
      throw new IllegalArgumentException("REFUSE fdwait JSTG-document mode: legacy"
          + " Java compiler retired; use --haskell program.jar native.out");
    }
    throw new IllegalArgumentException("usage: FdWaitHaskellCheck "
        + "--haskell program.jar native.out");
  }
}
