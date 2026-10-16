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
 * Runnable narrow Addr CAS transport proof: drives the real compiled
 * {@code SubwordAddrCasSelect.selectedEntry} ({@code Int# -> Int#}) over every
 * committed selector and compares each observed scalar against the native
 * oracle lines.
 *
 * <p>Entry ABI (mirrors {@code SubwordAddrCasSelect}; the argument is masked
 * to 5 bits, then {@code caseIdx = n div 2}, {@code observation = n mod 2}):
 * {@code selector = caseIdx * 2 + observation} with {@code caseIdx} in {@code
 * 0..15} and {@code observation} in {@code 0..1}. Observation 0 is the CAS
 * witness (the pre-CAS lane value, zero-extended); observation 1 is the
 * case-specific second observation. Cases 0-3 run 8-bit CAS at byte offsets
 * 0-3, 4-5 at the exact 1-byte tail (offset 7, win then loss), 6-7 are 8-bit
 * CAS over a 16-bit-initialized lane (mixed-width alias, full 16-bit lane
 * observed), 8-11 run 16-bit CAS at even tokens 0/2/4/6 (token 6 is the exact
 * 2-byte tail win), 12 is the exact-tail 16-bit loss, 13 is a 16-bit CAS over
 * byte-initialized storage (alias, overlapping byte observed), 14 proves the
 * same-cover 8-bit neighbor survives, and 15 proves the adjacent 16-bit lane
 * survives.
 *
 * <p>Inputs follow the {@code VecIntDivSelectCheck} pattern: {@code --jstg}
 * compiles every module document together (the SELECT document plus its
 * PROBES dependency; a single document is refused, never a shortcut), and
 * {@code --haskell} links a febuild program JAR instead. The oracle is always
 * the last argument: exactly 32 {@code "selector observation value"} lines.
 *
 * <p>Without the {@code atomicCasWord8Addr#}/{@code atomicCasWord16Addr#}
 * Spec/Admission registration this consumer refuses loudly (never skips): the
 * gate below fails before any sweep when either primop is unsupported.
 *
 * <p>Exact-span mode ({@code --exact-span}): drives the real compiled
 * {@code SubwordAddrCasExactSpanEntry.exactSpanEntry} ({@code Int# -> Int#})
 * over the same 32-selector shape (16 cases x 2 observations) with its own
 * 32-row native oracle from {@code SubwordAddrCasExactSpanNativeMain}. The
 * shared {@code SubwordAddrCasSelectBridge} runs both entries (each call is
 * a fresh lifetime-owned pinned array, so selectors cannot observe each
 * other). Oracles are mode-specific and never cross-fed: the exact-span
 * oracle must not be fed to the old entry, and the select oracle must not
 * be fed to the exact entry; a cross-fed sweep fails loudly on witness
 * mismatch, never passes silently.
 *
 * <p>Coverage pinned by this consumer: all 16 cases, both observations (32
 * selectors), including the legal exact logical tails, mixed-width alias
 * rows, and neighbor-preservation rows. Alias values are host-order-pinned
 * via the native oracle (same-host differential only). Out of scope:
 * boundary/alignment refusal probes (odd-token 16-bit lanes, out-of-span
 * tokens, closed/read-only/lifted-cell/non-NATIVE owners; covered by the
 * RTS check as loud refusals, never UB), high-bit input truncation (pinned
 * RTS-side), and ByteArray-Pin/native concurrent interop (ADR 0022 D5
 * UNQUALIFIED, never UB). Valid in-span cover tails (exact 1/2-byte
 * owners and {@code size % 4} remainder tails holding the full narrow
 * lane) are positive acceptance, never malformed-input refusals: they are
 * the exact-span corpus plus the RTS {@code SubwordAddrCasExactSpanCheck}
 * PENDING-SEAM targets, and {@code --require-seam} must fail until the
 * real integrator-owned exact-span envelope/gate works.
 */
public final class SubwordAddrCasSelectCheck {
  private SubwordAddrCasSelectCheck() {}

  private static final int CASES = 16;
  private static final int OBSERVATIONS = 2;
  private static final int SELECTORS = CASES * OBSERVATIONS;

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError("FAIL " + message);
    }
  }

  /** Refuse-not-skip gate: both narrow Addr CAS primops must be registered. */
  private static void requireRegistered(boolean exactSpan) {
    boolean cas8 = Primops.supported("atomicCasWord8Addr#");
    boolean cas16 = Primops.supported("atomicCasWord16Addr#");
    if (!cas8 || !cas16) {
      String mode = exactSpan ? "exact-span" : "select";
      throw new IllegalStateException(
          "REFUSE subwordaddrcas " + mode + " without registration: atomicCasWord8Addr# supported="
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

  private static Info link(Map<String, byte[]> files, boolean exactSpan) throws Exception {
    if (exactSpan) {
      return new Linker(files).link("SubwordAddrCasExactSpanEntry", "exactSpanEntry", 1,
          List.of("int"), List.of("int"));
    }
    return new Linker(files).link("SubwordAddrCasSelect", "selectedEntry", 1,
        List.of("int"), List.of("int"));
  }

  private static void sweep(Info entry, Path oracle, boolean exactSpan) throws Exception {
    List<String> lines = Files.readAllLines(oracle);
    require(lines.size() == SELECTORS,
        "oracle " + oracle + " has " + lines.size() + " lines, expected " + SELECTORS);
    int selectors = 0;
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
          selectors++;
          System.out.println(line);
        }
      }
    }
    require(selectors == SELECTORS, "selectors " + selectors + " != committed " + SELECTORS);
    if (exactSpan) {
      System.out.println("subwordaddrcas-exactspan-select PASS selectors=" + selectors
          + " cases=" + CASES);
    } else {
      System.out.println(
          "subwordaddrcas-select PASS selectors=" + selectors + " cases=" + CASES);
    }
  }

  public static void main(String[] args) throws Exception {
    boolean exactSpan = args.length > 0 && args[0].equals("--exact-span");
    int off = exactSpan ? 1 : 0;
    Map<String, byte[]> files;
    Path oracle;
    if (args.length - off >= 3 && args[off].equals("--jstg")) {
      // The select entry reaches the NOINLINE Probes, so every module
      // document (SELECT plus its Probes dependency) must be compiled
      // together; the exact-span entry is standalone (single-doc allowed).
      // The oracle is always the last argument and is mode-specific.
      List<Path> docs = new ArrayList<>();
      for (int i = off + 1; i < args.length - 1; i++) {
        docs.add(Path.of(args[i]));
      }
      if (!exactSpan && docs.size() < 2) {
        throw new IllegalArgumentException(
            "subwordaddrcas requires multi-doc JSTG inputs (SELECT + PROBES); got "
                + docs.size() + " document(s), refusing one-doc shortcut");
      }
      if (exactSpan && docs.isEmpty()) {
        throw new IllegalArgumentException(
            "subwordaddrcas exact-span requires at least one JSTG document");
      }
      requireRegistered(exactSpan);
      files = Main.compile(List.copyOf(docs));
      oracle = Path.of(args[args.length - 1]);
    } else if (args.length - off == 3 && args[off].equals("--haskell")) {
      requireRegistered(exactSpan);
      files = jarEntries(Path.of(args[off + 1]));
      oracle = Path.of(args[off + 2]);
    } else {
      System.err.println("usage: SubwordAddrCasSelectCheck [--exact-span]"
          + " --jstg SELECT.jstg.json PROBES.jstg.json [...] ORACLE"
          + " | [--exact-span] --haskell PROGRAM.jar ORACLE");
      System.exit(2);
      return;
    }
    sweep(link(files, exactSpan), oracle, exactSpan);
  }
}
