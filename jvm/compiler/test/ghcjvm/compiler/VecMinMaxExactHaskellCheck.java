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
 * Min/max exact-acceptance transport proof: drives the real compiled {@code
 * VecMinMaxSelected.entry} ({@code Int# -> Int#}) over every committed flat
 * selector and exact-matches each observed scalar against the independent
 * predeclared scalar expectation in {@link VecMinMaxExactCheck} (the scalar
 * expectation path versus the vector primop path). No weighted aggregate is
 * used anywhere: kind 0 selects lane bits (integer lanes sign/zero-extended
 * scalars, float/double lanes raw IEEE bits with NaN lanes mapped to the
 * canonical NaN) and kind 1 selects the NaN flag (float/double
 * self-inequality; integer lanes 0).
 *
 * <p>Status: STAGED blocked-on-emitter-wiring. The shared intake under test
 * runs in a parallel window; this consumer is authored for review and for
 * capture once that intake lands. Do not claim it runnable.
 * Integrator-owned dependency (this consumer runs only after that intake):
 * the 60-name shared Spec/PrimopFamily registration is already present
 * (verified 60/60 on the overlay tree, so the intake gate below passes);
 * still pending are CodegenCtx dispatch/ABI for the min/max emitters
 * including the STRUCT pack/unpack producer route, VecCarrier carriers,
 * general64 ({@code Int#} identity) result transport, the {@code
 * VecMinMaxSelected} entry compile, and the native/model oracle capture.
 *
 * <p>Link contract (narrow Slice IS the entry, no separate Entry module):
 * the flat case index passes through to the Selected case table unchanged,
 * so selector {@code n} observes exactly the selection the committed {@code
 * entry} arm for {@code n} computes: worker {@code w} at {@link
 * VecMinMaxExactCheck#workerBase}, case {@code c} and lane selector {@code
 * s = lane * 2 + kind} within the worker. If the entry module/closure is
 * ever renamed, the single {@link #link} call is the intake edit; nothing
 * else in this consumer depends on the name.
 *
 * <p>Comparison is exact {@code long} equality with no normalization
 * boundary: kind-0 rows must equal the predeclared {@link
 * VecMinMaxExactCheck.Exp#bits} exactly and kind-1 rows must equal {@code 1}
 * iff the predeclared {@link VecMinMaxExactCheck.Exp#nan} flag is set, else
 * {@code 0}. No assertion is weakened: every row must match exactly.
 * MINMAX-FP-001 is preserved exactly (either-operand-NaN implies NaN with
 * canonical bits on the bits selection; mixed +0/-0 implies -0 bits for min
 * and +0 bits for max; otherwise exact smaller/larger bits; ties select the
 * shared value). No native-vector-parity claim is made here: float vector
 * min/max are backend-undefined for signed-zero/NaN inputs, so FP zero/NaN
 * rows are target-defined legs, recorded coordinator-side on divergence,
 * never normalized here.
 *
 * <p>Coverage pinned by this consumer: all 60 workers (min/max over the 30
 * shapes in {@link VecMinMaxExactCheck#SHAPES} order) x cases-per-shape x
 * lanes x 2 kinds, i.e. exactly {@link VecMinMaxExactCheck#totalCases}
 * selectors (8064), plus the default-arm probe at 8064 exercising the
 * committed {@code _ -> -1#} arm. Out of scope: the native-vector
 * differential (HELD; separately labeled PENDING, never silently dropped),
 * and selectors above 8064 (out of contract by entry construction).
 *
 * <p>Stdout contract: every verified row is echoed as {@code "n observed"},
 * reproducing the expected bytes exactly. There is deliberately no PASS
 * trailer: any mismatch fails LOUD inside the sweep instead.
 *
 * <p>Refusal contract: when the shared 60-name Spec/PrimopFamily
 * registration is absent this consumer REFUSES (loud {@link AssertionError}
 * naming the missing intake). It never skips, never exits 0, and never
 * reports a pass on an unwired tree, in either CLI mode.
 */
public final class VecMinMaxExactHaskellCheck {
  private VecMinMaxExactHaskellCheck() {}

  /** Frozen Selected case count (flat selectors 0..8063; 8064 probes {@code _}). */
  private static final int CASE_COUNT = 8064;

  /** Narrow Slice IS the entry (no separate Entry module). */
  private static final String ENTRY_MODULE = "VecMinMaxSelected";
  private static final String ENTRY_CLOSURE = "entry";

  /** All 60 concrete min/max names in fixture order (min then max per shape). */
  private static List<String> allNames() {
    List<String> names = new ArrayList<>(60);
    for (VecMinMaxExactCheck.Shape shape : VecMinMaxExactCheck.SHAPES) {
      names.add("min" + shape.suffix() + "#");
      names.add("max" + shape.suffix() + "#");
    }
    return List.copyOf(names);
  }

  /**
   * Intake gate: REFUSE (never skip) unless every one of the 60 concrete
   * names is present in the shared Spec/PrimopFamily registration.
   */
  private static void requireSharedRegistration() {
    List<String> missing = new ArrayList<>();
    for (String name : allNames()) {
      if (!Primops.supported(name)) {
        missing.add(name);
      }
    }
    if (!missing.isEmpty()) {
      int shown = Math.min(5, missing.size());
      throw new AssertionError("REFUSED vecminmax-exact shared registration absent: missing "
          + missing.size() + "/60 (e.g. " + String.join(", ", missing.subList(0, shown)) + ")"
          + " -- integrator-owned Spec/PrimopFamily registration, CodegenCtx dispatch/ABI"
          + " (min/max emitters incl. STRUCT pack/unpack producer route),"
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
   * Decoded flat selector: shape/op/case/lane/kind per the committed entry
   * arm order (lane selector fastest, then case, then worker).
   */
  private record Sel(int shape, int op, int c, int lane, int kind) {}

  private static Sel decode(int n) {
    List<VecMinMaxExactCheck.Shape> shapes = VecMinMaxExactCheck.SHAPES;
    for (int w = 0; w < shapes.size() * 2; w++) {
      int shape = w / 2;
      int op = w % 2;
      VecMinMaxExactCheck.Shape sh = shapes.get(shape);
      int base = VecMinMaxExactCheck.workerBase(w);
      int perCase = sh.lanes() * 2;
      int width = sh.cases() * perCase;
      if (n >= base && n < base + width) {
        int rel = n - base;
        int c = rel / perCase;
        int s = rel % perCase;
        return new Sel(shape, op, c, s / 2, s % 2);
      }
    }
    throw new AssertionError("FAIL selector out of contract: " + n);
  }

  private static void sweep(Info entry) throws Exception {
    require(VecMinMaxExactCheck.totalCases() == CASE_COUNT,
        "totalCases " + VecMinMaxExactCheck.totalCases() + " != committed " + CASE_COUNT);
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
      // The Selected Slice IS the entry, so every module document is
      // compiled together (normally exactly one: SELECTED.jstg.json).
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
      System.err.println("usage: VecMinMaxExactHaskellCheck"
          + " --jstg SELECTED.jstg.json [MORE.jstg.json ...]"
          + " | --haskell PROGRAM.jar");
      System.exit(2);
      return;
    }
    sweep(link(files));
  }
}
