// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.AddrPointerAtomicHaskellBridge;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Byte-exact Haskell diff consumer for Addr pointer atomics.
 *
 * <p>Drives the real compiled {@code AddrPointerAtomicEntry.entry} ({@code
 * Int# -> Int#}) over all 16 selectors (8 cases x 2 observations) and reprints
 * each native oracle line byte-exact. There is deliberately no PASS trailer:
 * the reg_suite {@code haskell-diff} leg requires stdout to equal the native
 * oracle bytes exactly; any mismatch fails loudly.
 *
 * <p>Entry ABI mirrors {@code AddrPointerAtomicEntry}: {@code selector =
 * caseIdx * 2 + observation} with {@code caseIdx} in {@code 0..7} and {@code
 * observation} in {@code 0..1}. Observation 0 is the witness tag, observation
 * 1 the final cell tag (101 for t0, 202 for t1, -1 for null; never a raw
 * address). Cases cover CAS win/loss, null-win, null-expect loss, exchange,
 * exchange to/from null, and a reversed CAS win.
 *
 * <p>Inputs: {@code --jstg ENTRY.jstg.json [...] ORACLE} compiles the entry
 * document(s) together (standalone entry, single-doc allowed) and {@code
 * --haskell PROGRAM.jar ORACLE} links a febuild program JAR instead. The oracle
 * is always the last argument: exactly 16 {@code "selector observation value"}
 * lines from {@code AddrPointerAtomicNativeMain}. A missing or unreadable
 * oracle refuses fast with a {@code PENDING-CAPTURE} signal before any compile
 * or link: captures run in the integrator's leased window, never in this
 * consumer.
 *
 * <p>This consumer reuses the frozen runtime helper ({@code
 * ghcjvm.rts.AddrPointerAtomicOps#casAddr}/{@code #exchangeAddr}) and the
 * frozen emitter ({@code AddrPointerAtomicFamily}) via normal compilation;
 * it adds no helper, repair, or emitter of its own. Without the {@code
 * atomicCasAddrAddr#}/{@code atomicExchangeAddrAddr#} Spec/Admission
 * registration this consumer refuses loudly (never skips).
 *
 * <p>Pinned operands are explicitly kept alive in Haskell ({@code touch#} on
 * the cell plus both targets, sequenced after the final observation; {@code
 * keepAlive#} is the IO counterpart). ByteArray-Pin and native concurrent
 * interop (ADR 0022 D5) stay UNQUALIFIED, explicitly never UB. No new sharing
 * claim: each selector owns its arrays exclusively and sequentially.
 */
public final class AddrPointerAtomicHaskellCheck {
  private AddrPointerAtomicHaskellCheck() {}

  private static final int CASES = 8;
  private static final int OBSERVATIONS = 2;
  private static final int SELECTORS = CASES * OBSERVATIONS;

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError("FAIL " + message);
    }
  }

  /** Refuse-not-skip gate: both pointer-atomic primops must be registered. */
  private static void requireRegistered() {
    boolean cas = Primops.supported("atomicCasAddrAddr#");
    boolean xchg = Primops.supported("atomicExchangeAddrAddr#");
    if (!cas || !xchg) {
      throw new IllegalStateException(
          "REFUSE addrpointeratomic without registration: atomicCasAddrAddr# supported="
              + cas + " atomicExchangeAddrAddr# supported=" + xchg);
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
          "PENDING-CAPTURE addrpointeratomic: oracle " + oracle
              + " absent or unreadable (native capture runs in the integrator's"
              + " leased window); refusing sweep");
    }
  }

  /** Fail-fast input gate: every claimed program/document input must exist. */
  private static void requireInputFile(Path path, String role) {
    if (!Files.isRegularFile(path) || !Files.isReadable(path)) {
      throw new IllegalArgumentException(
          "REFUSE addrpointeratomic without " + role + ": " + path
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
    return new Linker(files).link("AddrPointerAtomicEntry", "entry", 1,
        List.of("int"), List.of("int"));
  }

  private static void sweep(Info entry, Path oracle) throws Exception {
    List<String> lines = Files.readAllLines(oracle);
    require(lines.size() == SELECTORS,
        "oracle " + oracle + " has " + lines.size() + " lines, expected " + SELECTORS);
    int reprinted = 0;
    try (AddrPointerAtomicHaskellBridge bridge = new AddrPointerAtomicHaskellBridge()) {
      int index = 0;
      for (int selector = 0; selector < CASES; selector++) {
        for (int observation = 0; observation < OBSERVATIONS; observation++) {
          int row = index + 1;
          String line = lines.get(index++);
          String[] parts = line.split(" ", -1);
          require(parts.length == 3, "oracle " + oracle + " row " + row
              + ": malformed oracle row: " + line);
          long wantSelector;
          long wantObservation;
          long want;
          try {
            wantSelector = Long.parseLong(parts[0]);
            wantObservation = Long.parseLong(parts[1]);
            want = Long.parseLong(parts[2]);
          } catch (NumberFormatException bad) {
            throw new AssertionError("FAIL oracle " + oracle + " row " + row
                + ": malformed oracle row: " + line + " (" + bad + ")");
          }
          require(wantSelector == selector && wantObservation == observation,
              "oracle " + oracle + " row " + row + ": misordered oracle row: " + line
                  + " expected " + selector + " " + observation);
          long packed = (long) selector * 2L + (long) observation;
          long observed = bridge.run(entry, packed);
          require(observed == want, "oracle " + oracle + " row " + row
              + ": native/JVM mismatch at " + line + ": selector=" + packed
              + " want=" + want + " observed=" + observed);
          System.out.println(line);
          reprinted++;
        }
      }
    }
    require(reprinted == SELECTORS,
        "reprinted " + reprinted + " != committed " + SELECTORS);
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    Path oracle;
    if (args.length >= 3 && args[0].equals("--jstg")) {
      List<Path> docs = new ArrayList<>();
      for (int i = 1; i < args.length - 1; i++) {
        docs.add(Path.of(args[i]));
      }
      if (docs.isEmpty()) {
        throw new IllegalArgumentException(
            "addrpointeratomic requires at least one JSTG document");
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
      oracle = Path.of(args[args.length - 1]);
      requireOracle(oracle);
      requireInputFile(program, "program JAR");
      requireRegistered();
      files = jarEntries(program);
    } else {
      System.err.println("usage: AddrPointerAtomicHaskellCheck"
          + " --jstg ENTRY.jstg.json [...] ORACLE"
          + " | --haskell PROGRAM.jar ORACLE");
      System.exit(2);
      return;
    }
    sweep(link(files), oracle);
  }
}
