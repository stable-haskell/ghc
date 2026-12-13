// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Con;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.StrerrorHaskellBridge;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Actual compiled-Haskell SAFE strerror continuation check. Only
 * {@code --haskell program.jar native.out} remains; the legacy
 * {@code --jstg} mode (the retired Java compiler) is retired
 * and refused.
 */
public final class StrerrorHaskellCheck {
  private StrerrorHaskellCheck() {}

  private static final List<String> LABELS = List.of(
      "enoent.status", "enoent.ref", "enoent.word", "enoent.buffer-nonempty",
      "enoent.buffer-terminated", "invalid.status", "invalid.ref", "invalid.word");

  private static void require(boolean ok, String message) {
    if (!ok) throw new AssertionError(message);
  }

  private static List<String> readOracle(Path file) throws IOException {
    List<String> lines = Files.readAllLines(file);
    require(lines.size() == LABELS.size(), "native row count " + lines.size());
    for (int i = 0; i < LABELS.size(); i++) {
      require(lines.get(i).startsWith(LABELS.get(i) + "="), "native row " + i + ": " + lines.get(i));
    }
    return lines;
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link("StrerrorEntry", "$wstrerrorEntry", 5,
        List.of("int32", "addr", "lifted", "int"), List.of("lifted", "int", "int"));
  }

  private static Map<String, byte[]> jarEntries(Path path) throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(path.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.isDirectory()) continue;
        try (var input = jar.getInputStream(entry)) {
          require(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
              "duplicate jar entry " + entry.getName());
        }
      }
    }
    return files;
  }

  private static List<String> execute(Info entry, List<String> oracle) throws Exception {
    ArrayList<String> actual = new ArrayList<>();
    Object live = Con.make(Info.constructor("strerror-live", 1, new byte[0]), new long[0], new Object[0]);
    int[][] cases = {{2, 4099, 0}, {Integer.MAX_VALUE, -1003, 22}};
    String[] labels = {"enoent", "invalid"};
    for (int row = 0; row < cases.length; row++) {
      int errno = cases[row][0], input = cases[row][1], expectedStatus = cases[row][2];
      NativeSegment buffer = new NativeSegment(512);
      boolean taskCompleted = false;
      try {
        for (int i = 0; i < 512; i++) buffer.setByte(i, (byte) 0xa5);
        StrerrorHaskellBridge.Result result =
            StrerrorHaskellBridge.run(entry, errno, input, buffer, live);
        taskCompleted = true;
        require(result.status() == expectedStatus, labels[row] + " status " + result.status());
        require(result.sameReference(), labels[row] + " live reference changed");
        require(result.word() == (long) input + 7L, labels[row] + " word continuation " + result.word());
        actual.add(labels[row] + ".status=" + result.status());
        actual.add(labels[row] + ".ref=1");
        actual.add(labels[row] + ".word=" + result.word());
        if (expectedStatus == 0) {
          require(result.nonempty(), "successful call did not write buffer");
          require(result.terminated(), "successful call did not write NUL");
          actual.add(labels[row] + ".buffer-nonempty=1");
          actual.add(labels[row] + ".buffer-terminated=1");
        }
      } finally {
        // A timed-out native request may still own this span. Keep it open on
        // that failure path; the bounded test process will release it at exit.
        if (taskCompleted) buffer.close();
      }
    }
    require(actual.equals(oracle), "compiled-Haskell mismatch\nexpected=" + oracle + "\nactual=" + actual);
    return actual;
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    Path nativeOutput;
    if (args.length == 3 && args[0].equals("--haskell")) {
      files = jarEntries(Path.of(args[1]));
      nativeOutput = Path.of(args[2]);
    } else if (args.length >= 1 && args[0].equals("--jstg")) {
      throw new IllegalArgumentException("REFUSE strerror --jstg: legacy Java compiler"
          + " mode retired; use --haskell program.jar native.out");
    } else {
      throw new IllegalArgumentException("usage: StrerrorHaskellCheck --haskell program.jar native.out");
    }
    List<String> output = execute(link(files), readOracle(nativeOutput));
    for (String line : output) System.out.println(line);
  }
}
