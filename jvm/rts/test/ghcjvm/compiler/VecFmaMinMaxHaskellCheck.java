// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.VecFmaMinMaxHaskellBridge;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * FMA/minmax transport proof: drives the real compiled {@code
 * VecFmaMinMaxEntry.entry} ({@code Int# -> Int#}) over every committed
 * case selector and exact-matches each observed scalar against the
 * expected bytes at the oracle path argument: the {@code "n value"} rows
 * the coordinator captures natively from {@code VecFmaMinMaxModelMain}
 * (the pinned native scalar-model route over {@code
 * VecFmaMinMaxModel.modelEntry}). Pinned AArch64 native-vector lowering
 * for these primops is HELD, so this consumer never reads native-vector
 * {@code VecFmaMinMaxSlice} output; the native-vector differential stays
 * a separately labeled PENDING leg (reg-suite {@code
 * native-vector-differential}), never a silent drop.
 *
 * <p>Status: STAGED blocked-on-shared-wiring. The shared intake under
 * test runs in a parallel window; this consumer is authored for review and
 * for capture once that intake lands. Do not claim it runnable.
 * Integrator-owned shared-wiring dependency (this consumer runs only after
 * that intake): shared Spec/PrimopFamily registration for all 84 concrete
 * names, CodegenCtx dispatch/ABI for the fused/minmax emitters, VecCarrier
 * carriers, general64 ({@code Int#} identity) result transport, the producer
 * capture of this lane's {@code VecFmaMinMaxEntry} entry module (source
 * supplied; ENTRY+SLICE febuild route pending), and the native/model oracle
 * capture.
 *
 * <p>Link contract (this lane's author-owned entry, {@code Int# -> Int#}
 * flat-selector passthrough mirroring the frozen shared case-table
 * dispatch): the flat case index passes through to the shared case table
 * unchanged, so selector {@code n} observes exactly ModelMain row {@code
 * n} (one case table emits both the Slice and the Model by construction,
 * so the entry-side dispatch shape matches the ModelMain capture row for
 * row). If the entry module/closure is ever renamed, the
 * single {@link #link} call is the intake edit; nothing else in this
 * consumer depends on the name.
 *
 * <p>Comparison is exact {@code long} equality with no normalization
 * boundary: the ModelMain row already is an {@code Int#} observation and
 * the entry transports it by identity, so a JVM {@code long} and the
 * expected decimal render the same value bit-for-bit. NaN lanes are
 * already folded to the canonical NaN by the shared obs-0 fold (exact)
 * and NaN counts ride obs-1 rows (classification-only); FP min/max
 * zero/NaN rows encode the frozen MINMAX-FP-001 rule as a target-defined
 * leg, recorded coordinator-side on divergence, never normalized here. No
 * assertion is weakened: every row must match exactly.
 *
 * <p>Coverage pinned by this consumer: all 24 FMA workers
 * (fmadd/fmsub/fnmadd/fnmsub over FloatX4/X8/X16 and DoubleX2/X4/X8) x 6
 * input classes x 2 observations (288 cases), all 48 integer min/max
 * workers x 4 cases (192 cases), all 12 FP min/max workers x 5 classes x 2
 * observations (120 cases), plus the committed default-arm probe at 600,
 * i.e. exactly 601 selectors. The expected bytes for all 601 rows are the
 * pinned native ModelMain capture. Out of scope: the native-vector
 * differential (HELD; separately labeled PENDING, never silently
 * dropped), and selectors above 600 (out of contract by entry
 * construction).
 *
 * <p>Stdout contract: every verified row is echoed as {@code "n observed"},
 * reproducing the expected bytes exactly (the reg-suite {@code
 * haskell-diff} leg byte-compares stdout against the pinned native
 * scalar-model oracle captured from {@code VecFmaMinMaxModelMain}). There
 * is deliberately no PASS trailer: any mismatch fails LOUD inside the
 * sweep instead.
 *
 * <p>Refusal contract: when the shared 84-name Spec/PrimopFamily
 * registration is absent this consumer REFUSES (loud {@link AssertionError}
 * naming the missing intake). It never skips, never exits 0, and never
 * reports a pass on an unwired tree. The legacy Java registration
 * query was factored into the pure frozen catalog {@code
 * VecFmaMinMaxFrozenCatalog} when {@code jvm/compiler/} retired; the
 * removed {@code --jstg} mode refuses loudly (exit 2) and only
 * {@code --haskell PROGRAM.jar} remains.
 */
public final class VecFmaMinMaxHaskellCheck {
  private VecFmaMinMaxHaskellCheck() {}

  /** Frozen shared case count ({@code VecFmaMinMaxModel.caseCount == 600}: one case
   * table emits both the Slice and the Model by construction); the ModelMain capture
   * adds the committed default-arm probe at 600, hence exactly 601 rows. */
  private static final int CASE_COUNT = 600;

  /** This lane's author-owned entry module/closure (see {@link #link}). */
  private static final String ENTRY_MODULE = "VecFmaMinMaxEntry";
  private static final String ENTRY_CLOSURE = "entry";

  private static final String[] FUSED_VERBS = {"fmadd", "fmsub", "fnmadd", "fnmsub"};
  private static final String[] FLOAT_CATALOG = {
      "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8"
  };

  // Independent catalog input: pinned ALL_VECTOR_TYPES, not family emitter keys.
  private static final String[] CATALOG = {
      "Int8X16", "Int16X8", "Int32X4", "Int64X2",
      "Int8X32", "Int16X16", "Int32X8", "Int64X4",
      "Int8X64", "Int16X32", "Int32X16", "Int64X8",
      "Word8X16", "Word16X8", "Word32X4", "Word64X2",
      "Word8X32", "Word16X16", "Word32X8", "Word64X4",
      "Word8X64", "Word16X32", "Word32X16", "Word64X8",
      "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8"
  };

  /** All 84 concrete slice names (24 fused + 60 min/max) in catalog order. */
  private static List<String> allNames() {
    List<String> names = new ArrayList<>(84);
    for (String vector : FLOAT_CATALOG) {
      for (String verb : FUSED_VERBS) {
        names.add(verb + vector + "#");
      }
    }
    for (String vector : CATALOG) {
      names.add("min" + vector + "#");
      names.add("max" + vector + "#");
    }
    return List.copyOf(names);
  }

  /**
   * Intake gate: REFUSE (never skip) unless every one of the 84 concrete
   * names is present in the shared Spec/PrimopFamily registration.
   * The registration query is the pure frozen catalog factored out of
   * the retired legacy Java compiler; out-of-family names must stay
   * refused (negative coverage exercised on every run).
   */
  private static void requireSharedRegistration() {
    require(VecFmaMinMaxFrozenCatalog.ALL84.size() == 84,
        "frozen catalog size " + VecFmaMinMaxFrozenCatalog.ALL84.size() + " != 84");
    require(!VecFmaMinMaxFrozenCatalog.supported84("fmaddFloatX4")
            && !VecFmaMinMaxFrozenCatalog.supported84("fmaddInt32X4#"),
        "frozen catalog admits out-of-family name");
    List<String> missing = new ArrayList<>();
    for (String name : allNames()) {
      if (!VecFmaMinMaxFrozenCatalog.supported84(name)) {
        missing.add(name);
      }
    }
    if (!missing.isEmpty()) {
      int shown = Math.min(5, missing.size());
      throw new AssertionError("REFUSED vecfmaminmax shared registration absent: missing "
          + missing.size() + "/84 (e.g. " + String.join(", ", missing.subList(0, shown)) + ")"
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

  private static long parseLong(String value, String where) {
    try {
      return Long.parseLong(value);
    } catch (NumberFormatException bad) {
      throw new AssertionError("FAIL " + where + " bad long: " + value + " (" + bad + ")");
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

  // Expected-bytes binding: modelOracle must be the pinned native
  // VecFmaMinMaxModelMain capture ("n value" rows 0..600), never
  // native-vector Slice output (HELD; native-vector-differential PENDING).
  private static void sweep(Info entry, Path modelOracle) throws Exception {
    List<String> lines = Files.readAllLines(modelOracle);
    require(lines.size() == CASE_COUNT + 1,
        "model-oracle rows " + lines.size() + " != committed " + (CASE_COUNT + 1));
    try (VecFmaMinMaxHaskellBridge bridge = new VecFmaMinMaxHaskellBridge()) {
      for (int n = 0; n <= CASE_COUNT; n++) {
        String where = modelOracle + " line " + (n + 1);
        String[] cols = lines.get(n).split(" ", -1);
        require(cols.length == 2, where + " columns " + cols.length);
        require(parseLong(cols[0], where) == n, where + " index not " + n + ": " + cols[0]);
        long want = parseLong(cols[1], where);
        long observed = bridge.run(entry, n);
        require(observed == want,
            where + " case=" + n + " want=" + want + " observed=" + observed);
        System.out.println(n + " " + observed);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    Map<String, byte[]> files;
    // Pinned native scalar-model capture from VecFmaMinMaxModelMain (see
    // sweep binding note); never native-vector Slice output (HELD).
    Path modelOracle;
    if (args.length >= 1 && args[0].equals("--jstg")) {
      // Removed mode (negative refusal coverage): the legacy --jstg leg
      // compiled JSTG documents through the retired Java compiler
      // (jvm/compiler/, deleted). It refuses loudly here; the only
      // supported route is the Haskell-compiler PROGRAM.jar below.
      System.err.println("REFUSED VecFmaMinMaxHaskellCheck --jstg removed:"
          + " legacy Java compiler retired; use --haskell PROGRAM.jar MODEL_ORACLE.out");
      System.exit(2);
      return;
    } else if (args.length == 3 && args[0].equals("--haskell")) {
      requireSharedRegistration();
      files = jarEntries(Path.of(args[1]));
      modelOracle = Path.of(args[2]);
    } else {
      System.err.println("usage: VecFmaMinMaxHaskellCheck"
          + " --haskell PROGRAM.jar MODEL_ORACLE.out");
      System.exit(2);
      return;
    }
    sweep(link(files), modelOracle);
  }
}
