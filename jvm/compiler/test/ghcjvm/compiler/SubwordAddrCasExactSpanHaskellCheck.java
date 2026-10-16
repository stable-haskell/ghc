// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.SubwordAddrCasSelectBridge;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Byte-exact Haskell diff consumer for the exact-span narrow Addr CAS corpus.
 *
 * <p>Drives the real compiled {@code SubwordAddrCasExactSpanEntry.exactSpanEntry}
 * ({@code Int# -> Int#}) over all 32 selectors (16 cases x 2 observations) and
 * reprints each native oracle line byte-exact. There is deliberately no PASS
 * trailer: the reg_suite {@code haskell-diff} leg requires stdout to equal the
 * native oracle bytes exactly; any mismatch fails loudly.
 *
 * <p>Entry ABI mirrors {@code SubwordAddrCasExactSpanEntry}: {@code
 * selector = caseIdx * 2 + observation} with {@code caseIdx} in {@code 0..15}
 * and {@code observation} in {@code 0..1}. Observation 0 is the CAS witness
 * (pre-CAS lane value, zero-extended); observation 1 is the case-specific
 * second observation (lane contents or neighbor lane). Cases cover exact
 * 1-byte owners, exact 2-byte owners, and size 5/6/7 remainder tails, plus
 * one cover-fits control (case 15) that passes pre-seam.
 *
 * <p>Inputs: {@code --jstg EXACT.jstg.json [...] ORACLE} compiles the exact-span
 * document(s) together (standalone entry, single-doc allowed) and {@code
 * --haskell PROGRAM.jar ORACLE} links a febuild program JAR instead. The oracle
 * is always the last argument: exactly 32 {@code "selector observation value"}
 * lines from {@code SubwordAddrCasExactSpanNativeMain}. This oracle is
 * mode-specific and must never be fed to the old {@code SubwordAddrCasSelect}
 * or {@code SubwordAddrCasEntry} corpora; a cross-fed sweep fails loudly.
 *
 * <p>The shared {@code SubwordAddrCasSelectBridge} runs the entry (each call
 * owns a fresh pinned array, so selectors cannot observe each other). Without
 * the {@code atomicCasWord8Addr#}/{@code atomicCasWord16Addr#} registration
 * this consumer refuses loudly (never skips).
 *
 * <p>Valid in-span cover tails are positive acceptance, never malformed-input
 * refusals: the RTS {@code SubwordAddrCasExactSpanCheck} reports them as
 * positive or PENDING-SEAM, and its {@code --require-seam} must fail until
 * the real integrator-owned exact-span envelope/gate works. ByteArray-Pin and
 * native concurrent interop (ADR 0022 D5) stay UNQUALIFIED, explicitly never
 * UB.
 */
public final class SubwordAddrCasExactSpanHaskellCheck {
  private SubwordAddrCasExactSpanHaskellCheck() {}

  private static final int CASES = 16;
  private static final int OBSERVATIONS = 2;
  private static final int SELECTORS = CASES * OBSERVATIONS;

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError("FAIL " + message);
    }
  }

  /** Refuse-not-skip gate: both narrow Addr CAS primops must be registered. */
  private static void requireRegistered() {
    boolean cas8 = Primops.supported("atomicCasWord8Addr#");
    boolean cas16 = Primops.supported("atomicCasWord16Addr#");
    if (!cas8 || !cas16) {
      throw new IllegalStateException(
          "REFUSE subwordaddrcas exact-span without registration: atomicCasWord8Addr# supported="
              + cas8 + " atomicCasWord16Addr# supported=" + cas16);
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
    return new Linker(files).link("SubwordAddrCasExactSpanEntry", "exactSpanEntry", 1,
        List.of("int"), List.of("int"));
  }

  private static void sweep(Info entry, Path oracle) throws Exception {
    List<String> lines = Files.readAllLines(oracle);
    require(lines.size() == SELECTORS,
        "oracle " + oracle + " has " + lines.size() + " lines, expected " + SELECTORS);
    try (SubwordAddrCasSelectBridge bridge = new SubwordAddrCasSelectBridge()) {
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
          System.out.println(line);
        }
      }
    }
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
            "subwordaddrcas exact-span requires at least one JSTG document");
      }
      requireRegistered();
      files = Main.compile(List.copyOf(docs));
      oracle = Path.of(args[args.length - 1]);
    } else if (args.length == 3 && args[0].equals("--haskell")) {
      requireRegistered();
      files = jarEntries(Path.of(args[1]));
      oracle = Path.of(args[2]);
    } else {
      System.err.println("usage: SubwordAddrCasExactSpanHaskellCheck"
          + " --jstg EXACT.jstg.json [...] ORACLE"
          + " | --haskell PROGRAM.jar ORACLE");
      System.exit(2);
      return;
    }
    sweep(link(files), oracle);
  }
}
