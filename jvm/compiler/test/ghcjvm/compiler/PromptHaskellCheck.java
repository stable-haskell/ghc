// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.PromptHaskellBridge;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Prepared actual-Haskell consumer. No frontend/native/JVM execution yet.
 * Requires the independently captured native six-row file to match the
 * predeclared prompt meanings before compiling or running the target.
 */
public final class PromptHaskellCheck {
  private PromptHaskellCheck() {}

  private record Case(long selector, long expected, boolean yields) {}

  // Fixed before any execution: value, yielded identity, continuation, catch, defaults.
  private static final List<Case> CASES = List.of(
      new Case(0, 40, false), new Case(1, 1, true), new Case(2, 43, true),
      new Case(3, 44, false), new Case(4, 77, false), new Case(-1, 77, false));

  private record Request(boolean jstg, List<Path> inputs, Path oracle) {}

  private static void require(boolean condition, String message) {
    if (!condition) {
      throw new AssertionError("FAIL " + message);
    }
  }

  private static void nativeOracle(Path path) throws IOException {
    StringBuilder rows = new StringBuilder();
    for (Case c : CASES) {
      rows.append(c.selector()).append(' ').append(c.expected()).append('\n');
    }
    byte[] expected = rows.toString().getBytes(StandardCharsets.US_ASCII);
    byte[] actual;
    try (var input = Files.newInputStream(path)) {
      actual = input.readNBytes(expected.length + 1);
    }
    require(Arrays.equals(actual, expected),
        "native oracle must be exactly the six predeclared LF/ASCII prompt rows");
  }

  private static Map<String, byte[]> jarEntries(Path path) throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(path.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var input = jar.getInputStream(entry)) {
            require(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
                "duplicate jar entry " + entry.getName());
          }
        }
      }
    }
    return files;
  }

  private static IllegalArgumentException usage() {
    return new IllegalArgumentException("usage: PromptHaskellCheck"
        + " --jstg PromptHaskellEntry.jstg.json [HOME.jstg.json ...] NATIVE.out"
        + " | --haskell PROGRAM.jar NATIVE.out");
  }

  private static Request arguments(String[] args) {
    if (args.length < 3
        || !(args[0].equals("--jstg") || args[0].equals("--haskell"))
        || (args[0].equals("--haskell") && args.length != 3)) {
      throw usage();
    }
    for (int i = 1; i < args.length; i++) {
      if (args[i].isEmpty() || args[i].startsWith("-")) {
        throw usage();
      }
    }
    List<Path> inputs = new ArrayList<>();
    for (int i = 1; i < args.length - 1; i++) {
      inputs.add(Path.of(args[i]));
    }
    return new Request(args[0].equals("--jstg"), List.copyOf(inputs),
        Path.of(args[args.length - 1]));
  }

  public static void main(String[] args) throws Exception {
    Request request = arguments(args);
    nativeOracle(request.oracle());
    // Supply all target home documents; the native printing Main is not a target dependency.
    Map<String, byte[]> files = request.jstg()
        ? Main.compile(request.inputs()) : jarEntries(request.inputs().getFirst());
    Info entry = new Linker(files).link("PromptHaskellEntry", "entry", 1,
        List.of("int"), List.of("int"));
    try (PromptHaskellBridge bridge = new PromptHaskellBridge()) {
      for (Case c : CASES) {
        long actual = bridge.run(entry, c.selector(), c.yields());
        require(actual == c.expected(), "selector=" + c.selector()
            + " want=" + c.expected() + " actual=" + actual);
        System.out.println(c.selector() + " " + actual);
      }
    }
  }
}
