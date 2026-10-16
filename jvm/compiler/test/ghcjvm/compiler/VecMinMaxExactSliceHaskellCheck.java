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
 * Min/max exact-acceptance SLICE runner (fpexec complete split): drives the
 * real compiled per-shape entry ({@code Int# -> Int#}) over every committed
 * local selector of ONE shape slice and exact-matches each observed scalar
 * against the independent predeclared scalar expectation in the UNCHANGED
 * {@link VecMinMaxExactCheck} oracle (that shape, both ops). The 30 slices
 * (shapes 0-29, entries {@code VecMinMaxExactSlNN.slEntry}) partition the
 * full 8064-row corpus with no skipped, deleted, or overlapping rows; slice
 * worker/builder bodies are byte-verbatim copies of the committed {@code
 * VecMinMaxSelected} arms and every slice local arm selects exactly the
 * worker/case/lane the committed full entry arm for the corresponding
 * global row computes. No weighted aggregate is used anywhere: kind 0
 * selects lane bits and kind 1 selects the NaN flag, exactly as the full
 * corpus.
 *
 * <p>Comparison is exact {@code long} equality with no normalization
 * boundary. MINMAX-FP-001 is preserved exactly. No native-vector-parity
 * claim is made here: float/double vector min/max are backend-undefined
 * for signed-zero/NaN inputs, so FP zero/NaN rows are target-defined legs,
 * recorded coordinator-side on divergence, never normalized here.
 *
 * <p>Coverage pinned by one run: exactly the slice's vector rows plus its
 * default-arm probe exercising the committed {@code _ -> -1#} arm. The
 * slice qualifies its rows ONLY; the 30 slice row counts sum to the full
 * 8064 (the native-vector differential stays HELD; separately labeled
 * PENDING, never silently dropped). Selectors above the slice count are
 * out of contract by entry construction.
 *
 * <p>Stdout contract: every verified row is echoed as {@code "n observed"},
 * reproducing the expected bytes exactly. There is deliberately no PASS
 * trailer: any mismatch fails LOUD inside the sweep instead.
 *
 * <p>Refusal contract: when the slice's 2-name Spec/PrimopFamily
 * registration is absent this consumer REFUSES (loud {@link AssertionError}
 * naming the missing intake). It never skips, never exits 0, and never
 * reports a pass on an unwired tree, in either CLI mode.
 */
public final class VecMinMaxExactSliceHaskellCheck {
  private VecMinMaxExactSliceHaskellCheck() {}

  /** Narrow Slice IS the entry (no separate Entry module). */
  private static final String ENTRY_CLOSURE = "slEntry";

  private static String entryModule(int shape) {
    return String.format("VecMinMaxExactSl%02d", shape);
  }

  /**
   * Intake gate: REFUSE (never skip) unless the slice's min+max names are
   * present in the shared Spec/PrimopFamily registration.
   */
  private static void requireSharedRegistration(int shape) {
    String suffix = VecMinMaxExactCheck.SHAPES.get(shape).suffix();
    List<String> missing = new ArrayList<>();
    for (String name : List.of("min" + suffix + "#", "max" + suffix + "#")) {
      if (!Primops.supported(name)) {
        missing.add(name);
      }
    }
    if (!missing.isEmpty()) {
      throw new AssertionError("REFUSED vecminmaxexact-slice" + shape
          + " shared registration absent: missing " + String.join(", ", missing)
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

  private static Info link(Map<String, byte[]> files, int shape) throws Exception {
    return new Linker(files).link(entryModule(shape), ENTRY_CLOSURE, 1,
        List.of("int"), List.of("int"));
  }

  /**
   * Decoded slice selector: op/case/lane/kind per the committed slice entry
   * arm order (lane selector fastest, then case, then worker min-then-max).
   */
  private record Sel(int op, int c, int lane, int kind) {}

  private static Sel decode(int shape, int n, int perWorker) {
    VecMinMaxExactCheck.Shape sh = VecMinMaxExactCheck.SHAPES.get(shape);
    int perCase = sh.lanes() * 2;
    if (n >= 0 && n < perWorker) {
      return new Sel(VecMinMaxExactCheck.OP_MIN, n / perCase, (n % perCase) / 2, n % 2);
    }
    if (n >= perWorker && n < 2 * perWorker) {
      int rel = n - perWorker;
      return new Sel(VecMinMaxExactCheck.OP_MAX, rel / perCase, (rel % perCase) / 2, rel % 2);
    }
    throw new AssertionError("FAIL selector out of contract: shape=" + shape + " n=" + n);
  }

  private static void sweep(Info entry, int shape) throws Exception {
    VecMinMaxExactCheck.Shape sh = VecMinMaxExactCheck.SHAPES.get(shape);
    int perWorker = sh.cases() * sh.lanes() * 2;
    int caseCount = 2 * perWorker;
    try (VecMinMaxExactHaskellBridge bridge = new VecMinMaxExactHaskellBridge()) {
      for (int n = 0; n < caseCount; n++) {
        Sel sel = decode(shape, n, perWorker);
        VecMinMaxExactCheck.Exp exp = VecMinMaxExactCheck.expected(
            shape, sel.op(), sel.c(), sel.lane());
        long want = sel.kind() == 0 ? exp.bits() : (exp.nan() ? 1L : 0L);
        long observed = bridge.run(entry, n);
        require(observed == want,
            "shape=" + shape + " case=" + n + " op=" + sel.op()
                + " c=" + sel.c() + " lane=" + sel.lane() + " kind=" + sel.kind()
                + " want=" + want + " observed=" + observed);
        System.out.println(n + " " + observed);
      }
      long observedDefault = bridge.run(entry, caseCount);
      require(observedDefault == -1L,
          "shape=" + shape + " default-arm probe case=" + caseCount
              + " want=-1 observed=" + observedDefault);
      System.out.println(caseCount + " " + observedDefault);
    }
  }

  private static int parseShape(String value) {
    int shape;
    try {
      shape = Integer.parseInt(value);
    } catch (NumberFormatException bad) {
      throw new AssertionError("FAIL bad shape: " + value + " (" + bad + ")");
    }
    require(shape >= 0 && shape < VecMinMaxExactCheck.SHAPES.size(),
        "shape out of range: " + shape);
    return shape;
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    int shape;
    if (args.length >= 3 && args[0].equals("--jstg")) {
      // The Slice IS the entry, so every module document is compiled
      // together (normally exactly one: SLnn.jstg.json).
      shape = parseShape(args[1]);
      List<Path> docs = new ArrayList<>();
      for (int i = 2; i < args.length; i++) {
        docs.add(Path.of(args[i]));
      }
      requireSharedRegistration(shape);
      files = Main.compile(List.copyOf(docs));
    } else if (args.length == 3 && args[0].equals("--haskell")) {
      shape = parseShape(args[1]);
      requireSharedRegistration(shape);
      files = jarEntries(Path.of(args[2]));
    } else {
      System.err.println("usage: VecMinMaxExactSliceHaskellCheck"
          + " --jstg SHAPE SLICE.jstg.json [MORE.jstg.json ...]"
          + " | --haskell SHAPE PROGRAM.jar");
      System.exit(2);
      return;
    }
    sweep(link(files, shape), shape);
  }
}
