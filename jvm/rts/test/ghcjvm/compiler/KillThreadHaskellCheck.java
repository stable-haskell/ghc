// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.KillThreadHaskellBridge;
import ghcjvm.rts.Linker;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Compiled killThread# leaf comparison against the retained native rows.
 * The legacy document mode, which depended on the retired Java compiler,
 * is removed and refuses through the usage path below.
 */
public final class KillThreadHaskellCheck {
  private KillThreadHaskellCheck() {}

  private static final List<String> EXPECTED = List.of(
      "dead.ref=1", "dead.word=4106",
      "self.unmasked.caught=1", "self.unmasked.post=0",
      "self.masked.caught=1", "self.masked.post=0",
      "self.uninterruptible.caught=1", "self.uninterruptible.post=0",
      "blocked.sender-parked=1", "blocked.early-return=0",
      "blocked.ref=1", "blocked.word=-996", "blocked.caught=1", "blocked.post=1");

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
    Info entry = new Linker(entries).link("KillThreadEntry", "killThreadEntry", 5,
        List.of("unlifted", "lifted", "lifted", "int"), List.of("lifted", "int"));
    return KillThreadHaskellBridge.run(entry);
  }

  private static void checkNativeRows(Path nativeOutput) throws Exception {
    List<String> nativeRows = Files.readAllLines(nativeOutput);
    if (!nativeRows.equals(EXPECTED)) {
      throw new AssertionError("native corpus differs from the retained 14-row contract: "
          + nativeRows);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      checkNativeRows(Path.of(args[2]));
      List<String> actual = runJar(Path.of(args[1]));
      if (!actual.equals(EXPECTED)) {
        throw new AssertionError("compiled program jar differs from the retained 14-row contract: "
            + actual);
      }
      actual.forEach(System.out::println);
      return;
    }
    // Negative refusal: the removed --jstg / document modes (every shape
    // other than --haskell PROGRAM.jar ORACLE) refuse here, never PASS.
    throw new IllegalArgumentException("usage: KillThreadHaskellCheck "
        + "--haskell program.jar native.out");
  }
}
