// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.SparkHaskellBridge;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Compiled spark-primop leaf comparison against the retained native rows.
 * The legacy document mode, which depended on the retired Java compiler,
 * is removed and refuses through the usage path below.
 */
public final class SparkHaskellCheck {
  private SparkHaskellCheck() {}

  private static final List<String> EXPECTED = List.of(
      "0 0", "1 0", "2 10", "3 1", "4 1", "5 42");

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
    Info entry = new Linker(entries).link("SparkPrimopEntry", "entry", 1,
        List.of("int"), List.of("int"));
    return SparkHaskellBridge.run(entry);
  }

  private static void checkNativeRows(Path nativeOutput) throws Exception {
    List<String> nativeRows = Files.readAllLines(nativeOutput);
    if (!nativeRows.equals(EXPECTED)) {
      throw new AssertionError("native corpus differs from the retained 6-row contract: "
          + nativeRows);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      checkNativeRows(Path.of(args[2]));
      List<String> actual = runJar(Path.of(args[1]));
      if (!actual.equals(EXPECTED)) {
        throw new AssertionError("compiled program jar differs from the retained 6-row contract: "
            + actual);
      }
      actual.forEach(System.out::println);
      return;
    }
    // Negative refusal: the removed --jstg / document modes (every shape
    // other than --haskell PROGRAM.jar ORACLE) refuse here, never PASS.
    throw new IllegalArgumentException("usage: SparkHaskellCheck "
        + "--haskell program.jar native.out");
  }
}
