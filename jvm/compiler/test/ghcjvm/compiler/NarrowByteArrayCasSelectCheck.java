// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.NarrowByteArrayCasSelectBridge;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Runnable narrow ByteArray CAS transport proof: drives the real compiled
 * {@code NarrowByteArrayCasSelect.selectedEntry} ({@code Int# -> Int#}) over
 * every committed selector and compares each observed scalar against the
 * native oracle lines.
 *
 * <p>Entry ABI (mirrors {@code NarrowByteArrayCasSelect}; the argument is
 * masked to 5 bits, then {@code caseIdx = n div 2}, {@code observation = n mod
 * 2}): {@code selector = caseIdx * 2 + observation} with {@code caseIdx} in
 * {@code 0..15} and {@code observation} in {@code 0..1}. Cases 0-3 run
 * {@code casInt8Array#} on heap lanes, 4-7 on pinned lanes, 8-11 run
 * {@code casInt16Array#} on heap lanes, and 12-15 on pinned lanes.
 * Observation 0 is the CAS witness, observation 1 the lane contents.
 *
 * <p>Inputs follow the {@code VecIntDivSelectCheck} pattern: {@code --jstg}
 * compiles every module document together (the SELECT document plus its
 * PROBES dependency; a single document is refused, never a shortcut), and
 * {@code --haskell} links a febuild program JAR instead. The oracle is always
 * the last argument: exactly 32 {@code "selector observation value"} lines.
 * A missing or unreadable oracle refuses fast with a {@code PENDING-CAPTURE}
 * signal before any compile or link: captures run in the integrator's leased
 * window, never in this consumer.
 *
 * <p>Without the {@code casInt8Array#}/{@code casInt16Array#} Spec/Admission
 * registration this consumer refuses loudly (never skips): the gate below
 * fails before any sweep when either primop is unsupported.
 *
 * <p>Coverage pinned by this consumer: all 16 cases, both observations (32
 * selectors). Out of scope: Addr lanes, raw/native sharing (D5
 * UNQUALIFIED, never UB), and refusal probes (covered by the RTS check).
 */
public final class NarrowByteArrayCasSelectCheck {
  private NarrowByteArrayCasSelectCheck() {}

  private static final int CASES = 16;
  private static final int OBSERVATIONS = 2;
  private static final int SELECTORS = CASES * OBSERVATIONS;

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError("FAIL " + message);
    }
  }

  /** Refuse-not-skip gate: both narrow CAS primops must be registered. */
  private static void requireRegistered() {
    boolean cas8 = Primops.supported("casInt8Array#");
    boolean cas16 = Primops.supported("casInt16Array#");
    if (!cas8 || !cas16) {
      throw new IllegalStateException(
          "REFUSE narrowbytearraycas select without registration: casInt8Array# supported="
              + cas8 + " casInt16Array# supported=" + cas16);
    }
  }

  /**
   * Fail-fast input gate: the oracle must exist before any compile or link. A
   * missing oracle means the native capture has not run yet (captures run in
   * the integrator's leased window, never in this consumer).
   */
  private static void requireOracle(Path oracle) {
    if (!Files.isRegularFile(oracle) || !Files.isReadable(oracle)) {
      throw new IllegalStateException(
          "PENDING-CAPTURE narrowbytearraycas select: oracle " + oracle
              + " absent or unreadable (native capture runs in the integrator's"
              + " leased window); refusing sweep");
    }
  }

  /** Fail-fast input gate: every claimed program/document input must exist. */
  private static void requireInputFile(Path path, String role) {
    if (!Files.isRegularFile(path) || !Files.isReadable(path)) {
      throw new IllegalArgumentException(
          "REFUSE narrowbytearraycas select without " + role + ": " + path
              + " absent or unreadable");
    }
  }

  private static Map<String, byte[]> jarEntries(Path path) throws IOException {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(path.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.isDirectory()) {
          continue;
        }
        try (var input = jar.getInputStream(entry)) {
          require(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
              "duplicate jar entry " + entry.getName());
        }
      }
    }
    return files;
  }

  private static Info link(Map<String, byte[]> files) throws Exception {
    return new Linker(files).link("NarrowByteArrayCasSelect", "selectedEntry", 1,
        List.of("int"), List.of("int"));
  }

  private static void sweep(Info entry, Path oracle) throws Exception {
    List<String> lines = Files.readAllLines(oracle);
    require(lines.size() == SELECTORS,
        "oracle " + oracle + " has " + lines.size() + " lines, expected " + SELECTORS);
    int selectors = 0;
    try (NarrowByteArrayCasSelectBridge bridge = new NarrowByteArrayCasSelectBridge()) {
      int index = 0;
      for (int selector = 0; selector < CASES; selector++) {
        for (int observation = 0; observation < OBSERVATIONS; observation++) {
          String line = lines.get(index++);
          String[] parts = line.split(" ", -1);
          require(parts.length == 3, "malformed oracle row: " + line);
          long wantSelector;
          long wantObservation;
          long want;
          try {
            wantSelector = Long.parseLong(parts[0]);
            wantObservation = Long.parseLong(parts[1]);
            want = Long.parseLong(parts[2]);
          } catch (NumberFormatException bad) {
            throw new AssertionError("FAIL malformed oracle row: " + line + " (" + bad + ")");
          }
          require(wantSelector == selector && wantObservation == observation,
              "misordered oracle row: " + line + " expected " + selector + " " + observation);
          long packed = (long) selector * 2L + (long) observation;
          long observed = bridge.run(entry, packed);
          require(observed == want, "native/JVM mismatch at " + line + ": selector=" + packed
              + " want=" + want + " observed=" + observed);
          selectors++;
          System.out.println(line);
        }
      }
    }
    require(selectors == SELECTORS, "selectors " + selectors + " != committed " + SELECTORS);
    System.out.println(
        "narrowbytearraycas-select PASS selectors=" + selectors + " cases=" + CASES);
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    Path oracle;
    if (args.length >= 3 && args[0].equals("--jstg")) {
      // The entry reaches the NOINLINE Probes, so every module document
      // (SELECT plus its Probes dependency) must be compiled together;
      // the oracle is always the last argument.
      List<Path> docs = new ArrayList<>();
      for (int i = 1; i < args.length - 1; i++) {
        docs.add(Path.of(args[i]));
      }
      if (docs.size() < 2) {
        throw new IllegalArgumentException(
            "narrowbytearraycas requires multi-doc JSTG inputs (SELECT + PROBES); got "
                + docs.size() + " document(s), refusing one-doc shortcut");
      }
      oracle = Path.of(args[args.length - 1]);
      requireOracle(oracle);
      for (Path doc : docs) {
        requireInputFile(doc, "JSTG document");
      }
      requireRegistered();
      files = Main.compile(List.copyOf(docs));
    } else if (args.length == 3 && args[0].equals("--haskell")) {
      Path program = Path.of(args[1]);
      oracle = Path.of(args[2]);
      requireOracle(oracle);
      requireInputFile(program, "program JAR");
      requireRegistered();
      files = jarEntries(program);
    } else {
      System.err.println("usage: NarrowByteArrayCasSelectCheck"
          + " --jstg SELECT.jstg.json PROBES.jstg.json [...] ORACLE"
          + " | --haskell PROGRAM.jar ORACLE");
      System.exit(2);
      return;
    }
    sweep(link(files), oracle);
  }
}
