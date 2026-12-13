// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.CatchStmHaskellBridge;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Compiled-Haskell consumer for the {@code catchSTM#} acceptance entries.
 *
 * <p>Drives the real linked {@code CatchStmEntry} bindings (dummy {@code
 * Int#} plus the zero-width state token, answering one {@code Int#} each)
 * on an owned scheduler session and compares the four {@code "<label>
 * <value>"} rows byte for byte against the native oracle ({@code
 * expected.txt}, sha256 {@code 49e48bd9...}, immutable). Row values are
 * never pinned here: the oracle file argument is the sole authority.
 *
 * <p>Entry bindings are bound from {@code CatchStmEntry.hs} and row labels
 * from {@code CatchStmNativeMain.hs} (nothing invented). The {@code
 * --haskell} mode reads a compiled program jar. The legacy {@code --jstg}
 * document mode, which depended on the retired Java compiler, is removed
 * and refuses through the usage path below.
 *
 * <p>Refusal, not skip: the shared {@code catchSTM#} wiring (Spec, Primops
 * registration, admission, dispatch; integrator-owned — {@code
 * CatchStmFamily} is driven directly until then) is absent, so until it
 * lands every target run fails here with {@code REFUSED} naming that
 * dependency. A refusal, a row mismatch, a fault, or a raise exits nonzero
 * and never prints the PASS line.
 */
public final class CatchStmHaskellCheck {
  private CatchStmHaskellCheck() {}

  private static final String MODULE = "CatchStmEntry";

  /** Ordered (binding, label) pairs bound from the fixture sources. */
  private static final List<List<String>> ENTRIES = List.of(
      List.of("entrySuccess", "success"),
      List.of("entryHandlerDiscards", "handler-discards"),
      List.of("entryHandlerWrites", "handler-writes"),
      List.of("entryRetryBypass", "retry-bypass"));

  private static final String SHARED_WIRING =
      "shared catchSTM# wiring (integrator-owned Spec/Primops/admission/dispatch"
          + " registration for catchSTM#; CatchStmFamily is driven directly until then)";

  private static final String USAGE = "usage: CatchStmHaskellCheck"
      + " --haskell PROGRAM.jar ORACLE";

  private static List<String> readOracle(Path file) throws Exception {
    List<String> rows = Files.readAllLines(file);
    if (rows.size() != ENTRIES.size()) {
      throw new AssertionError("FAIL native oracle row count " + rows.size()
          + ", expected " + ENTRIES.size());
    }
    for (int i = 0; i < ENTRIES.size(); i++) {
      String label = ENTRIES.get(i).get(1);
      if (!rows.get(i).startsWith(label + " ")) {
        throw new AssertionError("FAIL native oracle row " + i + " does not start with '"
            + label + " ': " + rows.get(i));
      }
    }
    return List.copyOf(rows);
  }

  private static List<Info> linkEntries(Map<String, byte[]> files) {
    try {
      Linker linker = new Linker(files);
      List<Info> entries = new ArrayList<>(ENTRIES.size());
      for (List<String> spec : ENTRIES) {
        // Arity 2 counts the zero-width state formal; rep lists carry only
        // the live Int# lane (the EtcTraceCheck IO-entry shape).
        entries.add(linker.link(MODULE, spec.get(0), 2, List.of("int"), List.of("int")));
      }
      return List.copyOf(entries);
    } catch (Linker.Refused | Loader.Rejected | Json.Refused e) {
      throw new AssertionError("REFUSED catchstm-consumer: link failed (" + e.getMessage()
          + "); missing " + SHARED_WIRING, e);
    }
  }

  private static List<String> runEntries(List<Info> entries) throws Exception {
    List<String> rows = new ArrayList<>(ENTRIES.size());
    try (CatchStmHaskellBridge bridge = new CatchStmHaskellBridge()) {
      for (int i = 0; i < ENTRIES.size(); i++) {
        long value = bridge.run(entries.get(i), 0L);
        rows.add(ENTRIES.get(i).get(1) + " " + value);
      }
    }
    return List.copyOf(rows);
  }

  private static void sweep(Map<String, byte[]> files, Path oracle) throws Exception {
    List<String> want = readOracle(oracle);
    List<String> actual = runEntries(linkEntries(files));
    if (!actual.equals(want)) {
      throw new AssertionError("FAIL compiled catchstm rows differ from the native oracle: "
          + "actual=" + actual + " oracle=" + want);
    }
    actual.forEach(System.out::println);
    System.out.println("catchstm-haskell PASS rows=" + actual.size());
  }

  private static Map<String, byte[]> jarEntries(Path program) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.isDirectory()) {
          continue;
        }
        String name = entry.getName();
        if (!name.endsWith(".class") && !name.endsWith(".link.json")) {
          continue;
        }
        try (var input = jar.getInputStream(entry)) {
          if (files.putIfAbsent(name, input.readAllBytes()) != null) {
            throw new AssertionError("FAIL duplicate program jar entry " + name);
          }
        }
      }
    }
    return files;
  }

  public static void main(String[] args) throws Exception {
    // Negative refusal: the removed --jstg mode (and every other shape)
    // falls through to the usage refusal and exits nonzero, never PASS.
    if (args.length == 3 && args[0].equals("--haskell")) {
      sweep(jarEntries(Path.of(args[1])), Path.of(args[2]));
      return;
    }
    System.err.println(USAGE);
    System.exit(2);
  }
}
