// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.PromptHaskellBridge;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * O0/O1 compiled continuation-corpus comparison against the retained native rows.
 *
 * <p>Consumes the committed ContinuationEntry corpus (entry :: Int# -&gt; Int#:
 * value/effects, tag discrimination, catches, abandonment, lifted masks,
 * concrete zero/mixed control0 results, defaults, T23513 action/handler/after
 * masks) through production Main.compile plus Linker and the committed
 * PromptHaskellBridge. Supply all target home documents; the native printing
 * Main is not a target dependency.
 *
 * <p>An unregistered control0#/prompt# program refuses at compile or link and
 * fails here explicitly. This consumer injects no Specs, skips nothing, and
 * edits no oracle: every row either matches or fails.
 */
public final class ContinuationHaskellCheck {
  private ContinuationHaskellCheck() {}

  private record Case(long selector, long expected, boolean yields, String observation) {}

  // Fixed before any execution, in native print order (negative default after 16).
  private static final List<Case> CASES = List.of(
      new Case(0, 100, false, "two resumptions of times-ten suffix (3, 7)"),
      new Case(1, 37, false, "supplied-action effect log (3 then 7)"),
      new Case(2, 2, false, "captured-suffix visit count"),
      new Case(3, 15, false, "nearest identical nested tag"),
      new Case(4, 5, false, "skip different inner tag"),
      new Case(5, 16, false, "restore different inner prompt (+1/+10)"),
      new Case(6, 14, false, "captured catch: normal plus caught"),
      new Case(7, 1, false, "caught-exception count"),
      new Case(8, 55, false, "abandonment handler result"),
      new Case(9, 0, false, "abandonment effect count"),
      new Case(10, 120, false, "lifted masks: abort/resumed/after"),
      new Case(11, 11, false, "no captured mask: during/after"),
      new Case(12, 61, false, "zero-lane control0 result"),
      new Case(13, 7, false, "mixed control0 Int# field"),
      new Case(14, Long.MIN_VALUE, false, "mixed control0 Double# raw -0.0 bits"),
      new Case(15, 1, false, "mixed control0 lifted WHNF identity"),
      new Case(16, 77, false, "ordinary default"),
      new Case(-1, 77, false, "negative default"),
      new Case(17, 0, false, "T23513 unmasked supplied-action mask"),
      new Case(18, 2, false, "T23513 unmasked handler mask"),
      new Case(19, 0, false, "T23513 unmasked after mask"),
      new Case(20, 2, false, "T23513 interruptible supplied-action mask"),
      new Case(21, 2, false, "T23513 interruptible handler mask"),
      new Case(22, 2, false, "T23513 interruptible after mask"),
      new Case(23, 1, false, "T23513 uninterruptible supplied-action mask"),
      new Case(24, 1, false, "T23513 uninterruptible handler mask"),
      new Case(25, 1, false, "T23513 uninterruptible after mask"));

  private static final List<String> EXPECTED = CASES.stream()
      .map(c -> c.selector() + " " + c.expected())
      .toList();

  private static void checkNativeRows(Path nativeOutput) throws Exception {
    List<String> nativeRows = Files.readAllLines(nativeOutput);
    if (!nativeRows.equals(EXPECTED)) {
      throw new AssertionError("native corpus differs from the retained 27-row contract: "
          + nativeRows);
    }
  }

  private static Map<String, byte[]> compile(Path document) throws Exception {
    try {
      return Main.compile(List.of(document));
    } catch (Json.Refused | Codegen.Failure | Admission.Inconsistent e) {
      throw new AssertionError("FAIL " + document.getFileName()
          + ": continuation target refused at compile;"
          + " control0#/prompt# registration missing: " + e.getMessage(), e);
    }
  }

  private static Info link(Map<String, byte[]> files, String origin) throws Exception {
    try {
      return new Linker(files).link("ContinuationEntry", "entry", 1,
          List.of("int"), List.of("int"));
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      throw new AssertionError("FAIL " + origin
          + ": continuation target refused at link;"
          + " control0#/prompt# registration missing: " + e.getMessage(), e);
    }
  }

  private static List<String> runCases(Info entry, String origin) {
    List<String> rows = new ArrayList<>(CASES.size());
    try (PromptHaskellBridge bridge = new PromptHaskellBridge()) {
      for (Case c : CASES) {
        long actual = bridge.run(entry, c.selector(), c.yields());
        if (actual != c.expected()) {
          throw new AssertionError("FAIL " + origin + " selector=" + c.selector()
              + " (" + c.observation() + ") want=" + c.expected() + " actual=" + actual);
        }
        rows.add(c.selector() + " " + actual);
      }
    }
    return List.copyOf(rows);
  }

  private static List<String> run(Path document) throws Exception {
    String origin = document.getFileName().toString();
    return runCases(link(compile(document), origin), origin);
  }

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
    String origin = program.getFileName().toString();
    return runCases(link(entries, origin), origin);
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      checkNativeRows(Path.of(args[2]));
      List<String> actual = runJar(Path.of(args[1]));
      if (!actual.equals(EXPECTED)) {
        throw new AssertionError("compiled program jar differs from the retained 27-row contract: "
            + actual);
      }
      actual.forEach(System.out::println);
      return;
    }
    if (args.length != 4 || !args[0].equals("--haskell")) {
      throw new IllegalArgumentException("usage: ContinuationHaskellCheck "
          + "--haskell program.jar native.out | --haskell O0.jstg.json O1.jstg.json native.out");
    }
    checkNativeRows(Path.of(args[3]));
    List<String> nativeRows = Files.readAllLines(Path.of(args[3]));
    for (Path document : List.of(Path.of(args[1]), Path.of(args[2]))) {
      List<String> actual = run(document);
      if (!actual.equals(nativeRows)) {
        throw new AssertionError(document.getFileName() + " compiled JVM rows differ: " + actual);
      }
      actual.forEach(System.out::println);
    }
    System.out.println("continuation-haskell PASS 27x2");
  }
}
