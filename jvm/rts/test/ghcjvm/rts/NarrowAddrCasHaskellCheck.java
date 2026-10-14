// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.file.Files;
import java.nio.file.Path;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.util.List;

/** Strict row-by-row runner for the compiled native/JVM CAS scalar corpus. */
public final class NarrowAddrCasHaskellCheck {
  private NarrowAddrCasHaskellCheck() {}

  private static void haskell(Path program, Path nativeOutput) throws Exception {
    List<String> rows = Files.readAllLines(nativeOutput);
    if (rows.size() != 16) throw new AssertionError("expected 16 oracle rows, found " + rows.size());
    PrintStream original = System.out;
    int index = 0;
    for (int selector = 0; selector < 8; selector++) {
      for (int observation = 0; observation < 2; observation++) {
        String line = rows.get(index++);
        String[] parts = line.split(" ", -1);
        if (parts.length != 3 || Integer.parseInt(parts[0]) != selector
            || Integer.parseInt(parts[1]) != observation) {
          throw new AssertionError("misordered or malformed oracle row: " + line);
        }
        long expected = Long.parseLong(parts[2]);
        ByteArrayOutputStream captured = new ByteArrayOutputStream();
        int status;
        try (PrintStream capture = new PrintStream(captured, true, java.nio.charset.StandardCharsets.UTF_8)) {
          System.setOut(capture);
          status = Main.run(new String[] {program.toString(), "NarrowAddrCasEntry.entry",
              Integer.toString(selector * 2 + observation)});
        } finally {
          System.setOut(original);
        }
        if (status != Abi.EXIT_OK) {
          throw new AssertionError("production Main.run failed for " + line + " status=" + status);
        }
        String[] actualRows = captured.toString(java.nio.charset.StandardCharsets.UTF_8)
            .strip().split("\\R");
        if (actualRows.length != 1 || Long.parseLong(actualRows[0]) != expected) {
          throw new AssertionError("native/JVM mismatch: " + line + " got " + captured);
        }
        System.out.println(line);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 3 || !args[0].equals("--haskell")) {
      throw new IllegalArgumentException("usage: --haskell PROGRAM.jar native.out");
    }
    haskell(Path.of(args[1]), Path.of(args[2]));
  }
}
