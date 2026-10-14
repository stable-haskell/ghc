// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** Runs the compiled entry once per native row through the production launcher. */
public final class NativeMathHaskellCheck {
  private static final List<String> UNARY = List.of(
      "expDouble#", "expm1Double#", "logDouble#", "log1pDouble#",
      "sinDouble#", "cosDouble#", "tanDouble#", "asinDouble#",
      "acosDouble#", "atanDouble#", "sinhDouble#", "coshDouble#",
      "tanhDouble#", "asinhDouble#", "acoshDouble#", "atanhDouble#",
      "expFloat#", "expm1Float#", "logFloat#", "log1pFloat#",
      "sinFloat#", "cosFloat#", "tanFloat#", "asinFloat#",
      "acosFloat#", "atanFloat#", "sinhFloat#", "coshFloat#",
      "tanhFloat#", "asinhFloat#", "acoshFloat#", "atanhFloat#");
  private static final int EDGES_PER_UNARY = 11;
  private static final int UNARY_ROWS = UNARY.size() * EDGES_PER_UNARY;
  private static final int POWER_ROWS = 7;
  private static final int ROWS = UNARY_ROWS + 2 * POWER_ROWS;

  private NativeMathHaskellCheck() {}

  private record Row(int index, String operation, int edge, long result) {}

  private static Row parse(String line, int expectedIndex) {
    String[] fields = line.split(" ", -1);
    if (fields.length != 4) {
      throw new AssertionError("native row must have four fields: " + line);
    }
    int index;
    int edge;
    long result;
    try {
      index = Integer.parseInt(fields[0]);
      edge = Integer.parseInt(fields[2]);
      result = Long.parseLong(fields[3]);
    } catch (NumberFormatException e) {
      throw new AssertionError("bad native row: " + line, e);
    }
    if (index != expectedIndex) {
      throw new AssertionError("native row index " + index + " != " + expectedIndex);
    }
    String operation;
    int expectedEdge;
    if (index < UNARY_ROWS) {
      operation = UNARY.get(index / EDGES_PER_UNARY);
      expectedEdge = index % EDGES_PER_UNARY;
    } else if (index < UNARY_ROWS + POWER_ROWS) {
      operation = "**##";
      expectedEdge = index - UNARY_ROWS;
    } else {
      operation = "powerFloat#";
      expectedEdge = index - UNARY_ROWS - POWER_ROWS;
    }
    if (!fields[1].equals(operation) || edge != expectedEdge) {
      throw new AssertionError("native row mapping mismatch at " + index + ": " + line
          + " expected " + operation + " edge " + expectedEdge);
    }
    return new Row(index, operation, edge, result);
  }

  private static String execute(Path program, int index) {
    PrintStream savedOut = System.out;
    PrintStream savedErr = System.err;
    ByteArrayOutputStream stdout = new ByteArrayOutputStream();
    ByteArrayOutputStream stderr = new ByteArrayOutputStream();
    int status;
    try (PrintStream out = new PrintStream(stdout, true, StandardCharsets.UTF_8);
         PrintStream err = new PrintStream(stderr, true, StandardCharsets.UTF_8)) {
      System.setOut(out);
      System.setErr(err);
      status = Main.run(new String[] {program.toString(), "NativeMathEntry.entry",
          Integer.toString(index)});
    } finally {
      System.setOut(savedOut);
      System.setErr(savedErr);
    }
    String got = stdout.toString(StandardCharsets.UTF_8).strip();
    if (status != Abi.EXIT_OK || !stderr.toString(StandardCharsets.UTF_8).isEmpty()) {
      throw new AssertionError("Main.run failed at row " + index + ": status=" + status
          + " stderr=" + stderr.toString(StandardCharsets.UTF_8));
    }
    if (got.isEmpty() || got.indexOf('\n') >= 0 || got.indexOf('\r') >= 0) {
      throw new AssertionError("Main.run did not emit one decimal result at row " + index
          + ": " + got);
    }
    return got;
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 3 || !args[0].equals("--haskell")) {
      throw new IllegalArgumentException(
          "usage: NativeMathHaskellCheck --haskell PROGRAM.jar native-output.txt");
    }
    Path program = Path.of(args[1]);
    Path nativeOutput = Path.of(args[2]);
    if (!Files.isRegularFile(program) || !Files.isRegularFile(nativeOutput)) {
      throw new IllegalArgumentException("program jar or native output is missing");
    }

    // Trusted test code owns profile selection; generated Haskell cannot reach it.
    NativeMath.selectNativeProfile();
    if (!NativeMath.isNativeProfile()) {
      throw new AssertionError("NativeMath profile selection did not take effect");
    }

    List<String> lines = Files.readAllLines(nativeOutput, StandardCharsets.UTF_8);
    if (lines.size() != ROWS) {
      throw new AssertionError("native corpus has " + lines.size() + " rows; expected " + ROWS);
    }
    Map<String, Integer> coverage = new LinkedHashMap<>();
    List<Row> rows = new ArrayList<>(ROWS);
    for (int i = 0; i < lines.size(); i++) {
      Row row = parse(lines.get(i), i);
      rows.add(row);
      coverage.merge(row.operation(), 1, Integer::sum);
    }
    for (String op : UNARY) {
      if (coverage.getOrDefault(op, 0) != EDGES_PER_UNARY) {
        throw new AssertionError("incomplete unary operation coverage: " + op);
      }
    }
    if (coverage.getOrDefault("**##", 0) != POWER_ROWS
        || coverage.getOrDefault("powerFloat#", 0) != POWER_ROWS
        || coverage.size() != 34) {
      throw new AssertionError("incomplete 34-operation coverage: " + coverage);
    }

    for (Row row : rows) {
      String actual = execute(program, row.index());
      String expected = Long.toString(row.result());
      if (!actual.equals(expected)) {
        throw new AssertionError("exact raw-result mismatch at row " + row.index() + " op "
            + row.operation() + " edge " + row.edge() + ": native=" + expected
            + " jvm=" + actual);
      }
    }
    System.out.println("NativeMathHaskellCheck: " + ROWS
        + " exact compiled-Haskell/native rows across " + coverage.size() + " primops");
  }
}
