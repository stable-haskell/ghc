// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;

/** Runs the compiled Haskell trace entry through Main and checks sink records. */
public final class EtcTraceHaskellCheck {
  private static final int ROWS = 6;

  private EtcTraceHaskellCheck() {}

  private static long parseNativeRow(String line, int expectedIndex) {
    String[] fields = line.split(" ", -1);
    if (fields.length != 2) {
      throw new AssertionError("native row must have two fields: " + line);
    }
    try {
      int index = Integer.parseInt(fields[0]);
      long result = Long.parseLong(fields[1]);
      if (index != expectedIndex) {
        throw new AssertionError("native row index " + index + " != " + expectedIndex);
      }
      if (result != expectedIndex) {
        throw new AssertionError("native result " + result + " != " + expectedIndex);
      }
      return result;
    } catch (NumberFormatException e) {
      throw new AssertionError("bad native row: " + line, e);
    }
  }

  private static String runEntry(Path program, int index) {
    PrintStream savedOut = System.out;
    PrintStream savedErr = System.err;
    ByteArrayOutputStream stdout = new ByteArrayOutputStream();
    ByteArrayOutputStream stderr = new ByteArrayOutputStream();
    int status;
    try (PrintStream out = new PrintStream(stdout, true, StandardCharsets.UTF_8);
         PrintStream err = new PrintStream(stderr, true, StandardCharsets.UTF_8)) {
      System.setOut(out);
      System.setErr(err);
      status = Main.run(new String[] {program.toString(), "EtcTraceEntry.entry",
          Integer.toString(index)});
    } finally {
      System.setOut(savedOut);
      System.setErr(savedErr);
    }
    String errText = stderr.toString(StandardCharsets.UTF_8);
    String outText = stdout.toString(StandardCharsets.UTF_8);
    if (status != Abi.EXIT_OK || !errText.isEmpty()) {
      throw new AssertionError("Main.run failed at row " + index + ": status=" + status
          + " stderr=" + errText);
    }
    String result = outText.strip();
    if (result.isEmpty() || result.indexOf('\n') >= 0 || result.indexOf('\r') >= 0) {
      throw new AssertionError("Main.run did not emit one result at row " + index
          + ": " + result);
    }
    return result;
  }

  private static void expectEvent(TraceSink.Event event, long seq, TraceSink.Kind kind,
                                  byte[] bytes) {
    if (event.seq() != seq || event.kind() != kind || event.cap() != 0
        || !Arrays.equals(event.bytes(), bytes)) {
      throw new AssertionError("unexpected event at sequence " + seq + ": " + event);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 3 || !args[0].equals("--haskell")) {
      throw new IllegalArgumentException(
          "usage: EtcTraceHaskellCheck --haskell PROGRAM.jar native-output.txt");
    }
    Path program = Path.of(args[1]);
    Path nativeOutput = Path.of(args[2]);
    if (!Files.isRegularFile(program) || !Files.isRegularFile(nativeOutput)) {
      throw new IllegalArgumentException("program jar or native output is missing");
    }
    List<String> lines = Files.readAllLines(nativeOutput, StandardCharsets.UTF_8);
    if (lines.size() != ROWS) {
      throw new AssertionError("native corpus has " + lines.size() + " rows; expected " + ROWS);
    }
    long[] nativeResults = new long[ROWS];
    for (int i = 0; i < ROWS; i++) {
      nativeResults[i] = parseNativeRow(lines.get(i), i);
    }

    TraceSink.resetForTest();
    try {
      TraceSink.setEnabled(true);
      for (int i = 0; i < ROWS; i++) {
        String actual = runEntry(program, i);
        if (!actual.equals(Long.toString(nativeResults[i]))) {
          throw new AssertionError("compiled-Haskell scalar mismatch at row " + i
              + ": native=" + nativeResults[i] + " jvm=" + actual);
        }
      }

      List<TraceSink.Event> events = TraceSink.drain();
      if (events.size() != 4) {
        throw new AssertionError("enabled cases emitted " + events.size() + " records; expected 4");
      }
      expectEvent(events.get(0), 0, TraceSink.Kind.EVENT,
          "event".getBytes(StandardCharsets.US_ASCII));
      expectEvent(events.get(1), 1, TraceSink.Kind.BINARY,
          new byte[] {'b', 0, 'y'});
      expectEvent(events.get(2), 2, TraceSink.Kind.MARKER,
          "mark".getBytes(StandardCharsets.US_ASCII));
      expectEvent(events.get(3), 3, TraceSink.Kind.BINARY, new byte[0]);
      if (TraceSink.drainDropped() != 0 || TraceSink.drainRejectedOversize() != 2) {
        throw new AssertionError("enabled counters do not show exactly two oversize rejects");
      }
      if (TraceSink.staticBytesReadForTest != 14) {
        throw new AssertionError("enabled cases read " + TraceSink.staticBytesReadForTest
            + " static bytes; expected 14 (oversize binary lengths must reject before reads)");
      }

      TraceSink.setEnabled(false);
      for (int i = 0; i < ROWS; i++) {
        String disabledResult = runEntry(program, i);
        if (!disabledResult.equals(Long.toString(nativeResults[i]))) {
          throw new AssertionError("disabled compiled-Haskell scalar mismatch at row " + i
              + ": native=" + nativeResults[i] + " jvm=" + disabledResult);
        }
      }
      if (!TraceSink.drain().isEmpty() || TraceSink.drainDropped() != 0
          || TraceSink.drainRejectedOversize() != 0 || TraceSink.staticBytesReadForTest != 14) {
        throw new AssertionError("disabled trace primops emitted or rejected records");
      }
      System.out.println(
          "EtcTraceHaskellCheck: 6 scalar rows twice; enabled records and disabled silence passed");
    } finally {
      TraceSink.resetForTest();
    }
  }
}
