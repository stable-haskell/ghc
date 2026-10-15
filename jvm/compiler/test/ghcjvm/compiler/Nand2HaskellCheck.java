// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Nand2HaskellBridge;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * O0/O1 compiled fetchNand entry comparison against the native oracle rows.
 *
 * <p>STATUS: blocked-on-nand-adoption. NAND registration is Main-owned and
 * still pending; this consumer routes strictly through the normal
 * {@code Main.compile} + {@code Linker} path (standalone JSTG mode) and the
 * normal program-JAR path (reg-suite mode), so it qualifies unmodified once
 * the coordinator-owned D5 NAND integration lands and the native oracle
 * corpus is captured.
 *
 * <p>Row contract (bound from {@code Nand2NativeMain.hs}, nothing invented):
 * 26 rows, one per selector 0-25, each {@code "<selector> <fold>"}. No
 * retained expected folds live here; every mode demands an exact row match
 * against the oracle path argument, which the native leg captures later.
 */
public final class Nand2HaskellCheck {
  private Nand2HaskellCheck() {}

  /** Oracle row count: selectors 0-25 (25 arms plus the default-arm probe). */
  private static final int ARM_COUNT = 26;

  private static List<String> readOracle(Path file) throws Exception {
    List<String> rows = Files.readAllLines(file);
    if (rows.size() != ARM_COUNT) {
      throw new AssertionError("native oracle row count " + rows.size()
          + ", expected " + ARM_COUNT);
    }
    for (int i = 0; i < ARM_COUNT; i++) {
      if (!rows.get(i).startsWith(i + " ")) {
        throw new AssertionError("native oracle row " + i + " does not start with '" + i + " ': "
            + rows.get(i));
      }
    }
    return rows;
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link("Nand2Entry", "entry", 1, List.of("int"), List.of("int"));
  }

  private static List<String> runDocs(List<Path> documents) throws Exception {
    // Nand2Entry imports Nand2Slice: every home-module document
    // (Entry plus its Slice dependency) compiles together. The
    // single-document form silently drops the Slice import.
    return Nand2HaskellBridge.run(link(Main.compile(List.copyOf(documents))));
  }

  private static List<String> runJar(Path program) throws Exception {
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
    return Nand2HaskellBridge.run(link(entries));
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      List<String> oracle = readOracle(Path.of(args[2]));
      List<String> actual = runJar(Path.of(args[1]));
      if (!actual.equals(oracle)) {
        throw new AssertionError("compiled program jar differs from the native oracle: "
            + actual);
      }
      actual.forEach(System.out::println);
      return;
    }
    if (args.length >= 4 && args[0].equals("--haskell")) {
      // Optimization levels stay paired per invocation: pass all
      // same-level home docs (Entry + Slice) plus the oracle, e.g.
      // --haskell O1Entry.json O1Slice.json native.out, once per
      // level. Each level prints its 26 rows on match.
      List<Path> documents = new ArrayList<>();
      for (int i = 1; i < args.length - 1; i++) {
        documents.add(Path.of(args[i]));
      }
      List<String> oracle = readOracle(Path.of(args[args.length - 1]));
      List<String> actual = runDocs(documents);
      if (!actual.equals(oracle)) {
        throw new AssertionError("compiled JVM rows differ from the native oracle: " + actual);
      }
      actual.forEach(System.out::println);
      return;
    }
    throw new IllegalArgumentException("usage: Nand2HaskellCheck "
        + "--haskell program.jar native.out | --haskell ENTRY.jstg.json [SLICE.jstg.json ...] native.out");
  }
}
