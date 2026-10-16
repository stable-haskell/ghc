// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.VecMinMaxExactHaskellBridge;
import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Min/max exact-acceptance NARROW probe 2, double+word (fpexec partial
 * slice): drives the real compiled {@code
 * VecMinMaxExactProbeDW.probeEntryDW} ({@code Int# -> Int#}) over every
 * committed probe selector and exact-matches each observed scalar against
 * the independent predeclared scalar expectation in {@link
 * VecMinMaxExactCheck} (shape 27/min + shape 18/max rows only). Two
 * workers: {@code minDoubleX2#} (probe cases 0-31, c 0..7 x s 0..3) and
 * {@code maxWord32X4#} (probe cases 32-63, c 0..3 x s 0..7), plus the
 * default probe at 64. Worker/builder bodies are byte-verbatim copies of
 * the committed {@code VecMinMaxSelected} arms (shared by construction);
 * the independent leg is this scalar expectation path versus the vector
 * primop path. No weighted aggregate is used anywhere: kind 0 selects lane
 * bits and kind 1 selects the NaN flag, exactly as the full corpus.
 *
 * <p>Comparison is exact {@code long} equality with no normalization
 * boundary. MINMAX-FP-001 is preserved exactly. No native-vector-parity
 * claim is made here: double vector min/max are backend-undefined for
 * signed-zero/NaN inputs, so FP zero/NaN rows are target-defined legs,
 * recorded coordinator-side on divergence, never normalized here.
 *
 * <p>Coverage pinned by this consumer: exactly 64 probe selectors plus the
 * default-arm probe at 64 exercising the committed {@code _ -> -1#} arm.
 * This probe qualifies its selected rows ONLY: not the 8064-row corpus, not
 * all 60 names, and not the native-vector differential (HELD; separately
 * labeled PENDING, never silently dropped). Selectors above 64 are out of
 * contract by entry construction.
 *
 * <p>Stdout contract: every verified row is echoed as {@code "n observed"},
 * reproducing the expected bytes exactly. There is deliberately no PASS
 * trailer: any mismatch fails LOUD inside the sweep instead.
 *
 * <p>Refusal contract: when the 2-name probe Spec/PrimopFamily registration
 * is absent this consumer REFUSES (loud {@link AssertionError} naming the
 * missing intake). It never skips, never exits 0, and never reports a pass
 * on an unwired tree, in either CLI mode.
 */
public final class VecMinMaxExactProbeDWHaskellCheck {
  private VecMinMaxExactProbeDWHaskellCheck() {}

  /** Frozen probe case count (vector cases 0-63; 64 probes {@code _}). */
  private static final int CASE_COUNT = 64;

  /** Narrow Slice IS the entry (no separate Entry module). */
  private static final String ENTRY_MODULE = "VecMinMaxExactProbeDW";
  private static final String ENTRY_CLOSURE = "probeEntryDW";

  /** The two concrete probe names. */
  private static final List<String> PROBE_NAMES =
      List.of("minDoubleX2#", "maxWord32X4#");

  /** Probe worker 0: DoubleX2/min (shape 27, op 0), 32 selectors. */
  private static final int SHAPE0 = 27;
  private static final int OP0 = VecMinMaxExactCheck.OP_MIN;
  private static final int WIDTH0 = 32;

  /** Probe worker 1: Word32X4/max (shape 18, op 1), 32 selectors. */
  private static final int SHAPE1 = 18;
  private static final int OP1 = VecMinMaxExactCheck.OP_MAX;

  /**
   * Intake gate: REFUSE (never skip) unless both probe names are present
   * in the shared Spec/PrimopFamily registration.
   */
  private static void requireSharedRegistration() {
    List<String> missing = new ArrayList<>();
    for (String name : PROBE_NAMES) {
      if (!Primops.supported(name)) {
        missing.add(name);
      }
    }
    if (!missing.isEmpty()) {
      throw new AssertionError("REFUSED vecminmaxexact-probedw shared registration absent: missing "
          + String.join(", ", missing)
          + " -- integrator-owned Spec/PrimopFamily registration, CodegenCtx dispatch/ABI,"
          + " VecCarrier carriers, and general64 result transport must land first;"
          + " this consumer runs after that intake, it never skips");
    }
  }

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new AssertionError("FAIL " + message);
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
    return new Linker(files).link(ENTRY_MODULE, ENTRY_CLOSURE, 1,
        List.of("int"), List.of("int"));
  }

  /**
   * Decoded probe selector: shape/op/case/lane/kind per the committed probe
   * entry arm order (lane selector fastest, then case, then worker).
   */
  private record Sel(int shape, int op, int c, int lane, int kind) {}

  private static Sel decode(int n) {
    if (n >= 0 && n < WIDTH0) {
      int c = n / 4;
      int s = n % 4;
      return new Sel(SHAPE0, OP0, c, s / 2, s % 2);
    }
    if (n >= WIDTH0 && n < CASE_COUNT) {
      int rel = n - WIDTH0;
      int c = rel / 8;
      int s = rel % 8;
      return new Sel(SHAPE1, OP1, c, s / 2, s % 2);
    }
    throw new AssertionError("FAIL selector out of contract: " + n);
  }

  private static void sweep(Info entry) throws Exception {
    try (VecMinMaxExactHaskellBridge bridge = new VecMinMaxExactHaskellBridge()) {
      for (int n = 0; n < CASE_COUNT; n++) {
        Sel sel = decode(n);
        VecMinMaxExactCheck.Exp exp = VecMinMaxExactCheck.expected(
            sel.shape(), sel.op(), sel.c(), sel.lane());
        long want = sel.kind() == 0 ? exp.bits() : (exp.nan() ? 1L : 0L);
        long observed = bridge.run(entry, n);
        require(observed == want,
            "case=" + n + " shape=" + sel.shape() + " op=" + sel.op()
                + " c=" + sel.c() + " lane=" + sel.lane() + " kind=" + sel.kind()
                + " want=" + want + " observed=" + observed);
        System.out.println(n + " " + observed);
      }
      long observedDefault = bridge.run(entry, CASE_COUNT);
      require(observedDefault == -1L,
          "default-arm probe case=" + CASE_COUNT + " want=-1 observed=" + observedDefault);
      System.out.println(CASE_COUNT + " " + observedDefault);
    }
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    if (args.length >= 2 && args[0].equals("--jstg")) {
      // The probe Slice IS the entry, so every module document is
      // compiled together (normally exactly one: PROBE.jstg.json).
      List<Path> docs = new ArrayList<>();
      for (int i = 1; i < args.length; i++) {
        docs.add(Path.of(args[i]));
      }
      requireSharedRegistration();
      files = Main.compile(List.copyOf(docs));
    } else if (args.length == 2 && args[0].equals("--haskell")) {
      requireSharedRegistration();
      files = jarEntries(Path.of(args[1]));
    } else {
      System.err.println("usage: VecMinMaxExactProbeDWHaskellCheck"
          + " --jstg PROBE.jstg.json [MORE.jstg.json ...]"
          + " | --haskell PROGRAM.jar");
      System.exit(2);
      return;
    }
    sweep(link(files));
  }
}
