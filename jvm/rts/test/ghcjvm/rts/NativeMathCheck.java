// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Goal 0024 W1 bounded native-libm seam probe for {@link NativeMath}.
 *
 * <p>Phase G proves the native-access gate fails closed: in-process the
 * gate passes under the required flag, and a subprocess deliberately
 * launched without the flag must refuse loudly. Phase 0 pins the pure
 * profile: before selection every facade entry refuses. Phase 1 selects
 * the native profile (idempotent) and records OS and library identity.
 * Phase 2 verifies all 34 frozen symbols bind to nonzero addresses.
 * Phase 3 issues one ordinary in-domain value per op per width and
 * requires finite results. Phase 4 compares the four retained native rows
 * verbatim (expD(1), expm1D(1), logF(0x3f7ffffe), one tanD 2-ulp row).
 * Phase 5 pins IEEE/C99-mandated exact edges (signed zeros, infinities,
 * domain NaNs, pow special cases) plus subnormal observations.
 * Signaling-NaN rows are printed observation-only: no sNaN corpus exists,
 * so nothing there is asserted.
 *
 * <p>Child mode {@code --probe-native-access} exercises only the gate (no
 * selection, no library load) for the Phase G subprocess regression: it
 * prints {@code ACCESS-GRANTED} and exits 0 when native access is granted,
 * or {@code ACCESS-DENIED: REFUSED...} and exits 2 on denial.
 *
 * <p>Partition modes for deny-fork sandboxes (identical criteria, no
 * spawn): {@code --assert-denied} asserts denial in-process and exits 0
 * ({@code denied-asserted}); {@code --no-denied-spawn} runs the suite
 * minus the nested spawn (26 cases).
 *
 * <p>Every expected value is a hardcoded bit pattern; this probe consults
 * no oracle file and invents no tolerance. Run narrow:
 * {@code javac --release 25 -Xlint:all -Werror} and
 * {@code java --enable-native-access=ALL-UNNAMED -Xmx1g -Xverify:all}.
 */
public final class NativeMathCheck {
  private NativeMathCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  // Double lane constants (raw bits).
  private static final long D_ONE = 0x3FF0000000000000L;
  private static final long D_TWO = 0x4000000000000000L;
  private static final long D_THREE = 0x4008000000000000L;
  private static final long D_FOUR = 0x4010000000000000L;
  private static final long D_FIVE = 0x4014000000000000L;
  private static final long D_SIX_IN = 0x4018000000000000L;
  private static final long D_24 = 0x4038000000000000L;
  private static final long D_120 = 0x405E000000000000L;
  private static final long D_HALF = 0x3FE0000000000000L;
  private static final long D_NEG_ONE = 0xBFF0000000000000L;
  private static final long D_NEG_TWO = 0xC000000000000000L;
  private static final long D_PZERO = 0x0000000000000000L;
  private static final long D_NZERO = 0x8000000000000000L;
  private static final long D_PINF = 0x7FF0000000000000L;
  private static final long D_NINF = 0xFFF0000000000000L;
  private static final long D_QNAN_P = 0x7FF8000000012345L;
  private static final long D_QNAN_N = 0xFFF8000000012345L;
  private static final long D_SNAN_P = 0x7FF0000000000001L;
  private static final long D_SNAN_N = 0xFFF0000000000001L;
  private static final long D_MINSUB = 0x0000000000000001L;

  // Float lane constants (low32 bits, zero-extended).
  private static final long F_ONE = 0x3F800000L;
  private static final long F_TWO = 0x40000000L;
  private static final long F_THREE = 0x40400000L;
  private static final long F_HALF = 0x3F000000L;
  private static final long F_NEG_ONE = 0xBF800000L;
  private static final long F_PZERO = 0x00000000L;
  private static final long F_NZERO = 0x80000000L;
  private static final long F_PINF = 0x7F800000L;
  private static final long F_NINF = 0xFF800000L;
  private static final long F_QNAN_P = 0x7FC01234L;
  private static final long F_QNAN_N = 0xFFC01234L;
  private static final long F_SNAN_P = 0x7F800001L;
  private static final long F_SNAN_N = 0xFF800001L;
  private static final long F_MINSUB = 0x00000001L;

  // Retained native rows (staged MATH-EXP / MATH-TRIG reports).
  private static final long R_EXP1 = 0x4005BF0A8B145769L;
  private static final long R_EXPM1_1 = 0x3FFB7E151628AED3L;
  private static final long R_LOGF_IN = 0x3F7FFFFEL;
  private static final long R_LOGF = 0xB4000000L;
  private static final long R_TAN_IN = 0x4341C37937E08000L;
  private static final long R_TAN = 0xBFF3EC3AFB0422DEL;

  private static final List<String> FROZEN_TABLE = List.of(
    "exp:f64:1", "expf:f32:1",
    "expm1:f64:1", "expm1f:f32:1",
    "log:f64:1", "logf:f32:1",
    "log1p:f64:1", "log1pf:f32:1",
    "pow:f64:2", "powf:f32:2",
    "sin:f64:1", "sinf:f32:1",
    "cos:f64:1", "cosf:f32:1",
    "tan:f64:1", "tanf:f32:1",
    "asin:f64:1", "asinf:f32:1",
    "acos:f64:1", "acosf:f32:1",
    "atan:f64:1", "atanf:f32:1",
    "sinh:f64:1", "sinhf:f32:1",
    "cosh:f64:1", "coshf:f32:1",
    "tanh:f64:1", "tanhf:f32:1",
    "asinh:f64:1", "asinhf:f32:1",
    "acosh:f64:1", "acoshf:f32:1",
    "atanh:f64:1", "atanhf:f32:1");

  private interface D1 {
    long apply(long bits);
  }

  private interface F1 {
    long apply(long bits);
  }

  private interface D2 {
    long apply(long xBits, long yBits);
  }

  private interface F2 {
    long apply(long xBits, long yBits);
  }

  private record DRow(String name, D1 op, long in) {}

  private record FRow(String name, F1 op, long in) {}

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static String hx(long bits) {
    return String.format("%016x", bits);
  }

  private static String hx32(long bits) {
    return String.format("%08x", bits & 0xFFFFFFFFL);
  }

  private static boolean dFinite(long bits) {
    return Double.isFinite(Double.longBitsToDouble(bits));
  }

  private static boolean fFinite(long bits) {
    return Float.isFinite(Float.intBitsToFloat((int) bits));
  }

  private static boolean dNan(long bits) {
    return Double.isNaN(Double.longBitsToDouble(bits));
  }

  private static boolean fNan(long bits) {
    return Float.isNaN(Float.intBitsToFloat((int) bits));
  }

  public static void main(String[] args) {
    if (args.length > 0 && "--probe-native-access".equals(args[0])) {
      probeNativeAccessChild();
      return;
    }
    if (args.length > 0 && "--assert-denied".equals(args[0])) {
      assertDenied();
      return;
    }
    // Partitioned-suite mode: the full suite minus the nested denied-child
    // spawn (deny-fork sandboxes prohibit ProcessBuilder launches; the
    // denied leg covers gate.child-denied separately with identical
    // criteria). Default (no args) keeps the combined 27-case meaning.
    boolean allowSpawn = !(args.length > 0 && "--no-denied-spawn".equals(args[0]));
    nativeAccessGate(allowSpawn);
    pureRefusal();
    selectNative();
    bindings();
    ordinaryValues();
    retainedRows();
    exactEdges();
    qnanRows();
    subnormalRows();
    snanRows();
    stability();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("nativemath-cases " + passed);
  }

  /**
   * Child mode for the gate regression: exercises only the gate (no
   * selection, no library load). Prints {@code ACCESS-GRANTED} and exits 0
   * when native access is granted, or {@code ACCESS-DENIED: ...} and exits
   * 2 on {@code REFUSED} denial.
   */
  private static void probeNativeAccessChild() {
    try {
      NativeMath.requireNativeAccess();
    } catch (IllegalStateException e) {
      String detail = String.valueOf(e.getMessage());
      int nl = detail.indexOf('\n');
      if (nl >= 0) {
        detail = detail.substring(0, nl);
      }
      System.out.println("ACCESS-DENIED: " + detail);
      System.exit(2);
      return;
    }
    System.out.println("ACCESS-GRANTED");
    System.exit(0);
  }

  /**
   * Standalone denied-assertion mode (no spawn): requires denial with the
   * exact child criteria ({@code REFUSED} detail, no environment-leak
   * grant) and exits 0 after asserting, so the runner needs no exit-2
   * policy machinery. Run WITHOUT the native-access flag.
   */
  private static void assertDenied() {
    try {
      NativeMath.requireNativeAccess();
    } catch (IllegalStateException e) {
      String detail = String.valueOf(e.getMessage());
      if (!detail.contains("REFUSED")) {
        System.out.println("DENIED-WRONG-CAUSE: " + detail);
        System.exit(1);
        return;
      }
      System.out.println("ACCESS-DENIED: " + detail);
      System.out.println("denied-asserted");
      System.exit(0);
      return;
    }
    System.out.println("DENIED-LEAK: gate granted without the flag");
    System.exit(1);
  }

  /**
   * Phase G: the native-access gate fails closed. In-process it must pass
   * under the required flag; a subprocess deliberately launched without
   * the flag must refuse loudly (exit 2, {@code REFUSED} on stdout).
   * Neither leg loads the native library. When {@code allowSpawn} is
   * false the nested spawn (and only it) is omitted for deny-fork
   * sandboxes; the denied leg then carries the identical criteria.
   */
  private static void nativeAccessGate(boolean allowSpawn) {
    boolean granted = false;
    String grantDetail = "";
    try {
      NativeMath.requireNativeAccess();
      granted = true;
    } catch (IllegalStateException e) {
      grantDetail = String.valueOf(e.getMessage());
    }
    check("gate.inprocess-granted", granted,
        "gate refused despite --enable-native-access: " + grantDetail);
    if (!allowSpawn) {
      return;
    }

    String javaBin = System.getProperty("java.home") + "/bin/java";
    String classpath = System.getProperty("java.class.path");
    List<String> cmd = List.of(javaBin, "-Xmx1g", "-Xverify:all", "-cp", classpath,
        "ghcjvm.rts.NativeMathCheck", "--probe-native-access");
    Process child = null;
    boolean ran = false;
    int exit = -1;
    String out = "";
    String spawnDetail = "";
    try {
      ProcessBuilder pb = new ProcessBuilder(cmd);
      pb.redirectErrorStream(true);
      child = pb.start();
      if (!child.waitFor(60, TimeUnit.SECONDS)) {
        spawnDetail = "child timed out after 60s";
      } else {
        exit = child.exitValue();
        out = new String(child.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
        ran = true;
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      spawnDetail = "interrupted: " + e;
    } catch (Exception e) {
      spawnDetail = "cannot launch child: " + e;
    } finally {
      // Owned-child reap: never leave a live child behind, whatever path
      // above was taken. No-op once the child has already exited.
      if (child != null && child.isAlive()) {
        child.destroy();
        boolean reaped = false;
        try {
          reaped = child.waitFor(5, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
        if (!reaped) {
          child.destroyForcibly();
          try {
            reaped = child.waitFor(5, TimeUnit.SECONDS);
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
          }
        }
        if (reaped) {
          exit = child.exitValue();
          spawnDetail += " (reaped; exit=" + exit + ")";
        } else {
          spawnDetail += " (child still alive after forcible destroy)";
        }
      }
    }
    if (!ran) {
      check("gate.child-denied", false, spawnDetail);
      return;
    }
    String env = "JAVA_TOOL_OPTIONS=" + System.getenv("JAVA_TOOL_OPTIONS")
        + " JDK_JAVA_OPTIONS=" + System.getenv("JDK_JAVA_OPTIONS");
    if (exit == 0 && out.contains("ACCESS-GRANTED")) {
      check("gate.child-denied", false,
          "child granted without the flag; environment leak (" + env + ")");
      return;
    }
    boolean denied =
        exit == 2 && out.contains("ACCESS-DENIED") && out.contains("REFUSED");
    check("gate.child-denied", denied,
        "exit=" + exit + " out=" + out.trim() + " (" + env + ")");
  }

  /** Phase 0: pure profile refuses; frozen metadata is still published. */
  private static void pureRefusal() {
    check("pure.unselected", !NativeMath.isNativeProfile(), "native already selected");
    check("pure.expD-refuses", refuses(() -> NativeMath.expDouble(D_ONE)),
        "expDouble ran without selection");
    check("pure.expF-refuses", refuses(() -> NativeMath.expFloat(F_ONE)),
        "expFloat ran without selection");
    check("pure.powD-refuses", refuses(() -> NativeMath.powerDouble(D_TWO, D_THREE)),
        "powerDouble ran without selection");
    check("pure.powF-refuses", refuses(() -> NativeMath.powerFloat(F_TWO, F_THREE)),
        "powerFloat ran without selection");
    check("pure.atanhD-refuses", refuses(() -> NativeMath.atanhDouble(D_HALF)),
        "atanhDouble ran without selection");
    check("pure.tgammaD-refuses", refuses(() -> NativeMath.tgammaDouble(D_ONE)),
        "tgammaDouble ran without selection");
    check("pure.addr-refuses", refuses(() -> NativeMath.symbolAddress("exp")),
        "symbolAddress ran without selection");
    check("pure.library-unbound", NativeMath.boundLibraryPath() == null,
        "pure profile reported a bound library: " + NativeMath.boundLibraryPath());
    check("pure.table", NativeMath.symbolTable().equals(FROZEN_TABLE),
        "frozen table drifted: " + NativeMath.symbolTable());
    boolean frozen = false;
    try {
      NativeMath.symbolTable().add("sin:f64:1");
    } catch (UnsupportedOperationException e) {
      frozen = true;
    }
    check("pure.table-immutable", frozen, "symbolTable is mutable");
    check("pure.confinement", confinementHolds(), confinementDetail());
  }

  /**
   * Pins the visibility contract: selector, gate, metadata, flag, address,
   * and library diagnostic stay package-private (invisible to reflective public lookup,
   * hence to guest bytecode linking against public members), while a
   * sample operand lane stays public.
   */
  private static boolean confinementHolds() {
    return confinementDetail().isEmpty();
  }

  private static String confinementDetail() {
    String[] leaked = {
      publicLookup("method", "selectNativeProfile"),
      publicLookup("method", "requireNativeAccess"),
      publicLookup("method", "symbolTable"),
      publicLookup("method", "isNativeProfile"),
      publicLookup("method", "symbolAddress", String.class),
      publicLookup("field", "LIBRARY_PATH"),
      publicLookup("method", "boundLibraryPath"),
    };
    StringBuilder sb = new StringBuilder();
    for (String leak : leaked) {
      if (!leak.isEmpty()) {
        if (sb.length() > 0) {
          sb.append("; ");
        }
        sb.append(leak);
      }
    }
    try {
      NativeMath.class.getMethod("expDouble", long.class);
      NativeMath.class.getMethod("powerFloat", long.class, long.class);
    } catch (NoSuchMethodException e) {
      if (sb.length() > 0) {
        sb.append("; ");
      }
      sb.append("operand lane not public: ").append(e.getMessage());
    }
    return sb.toString();
  }

  private static String publicLookup(String kind, String name, Class<?>... params) {
    try {
      if ("method".equals(kind)) {
        NativeMath.class.getMethod(name, params);
      } else {
        NativeMath.class.getField(name);
      }
    } catch (NoSuchMethodException | NoSuchFieldException e) {
      return "";
    }
    return name + " is public (must be package-private)";
  }

  /** Phase 1: one-way selection plus runtime identity record. */
  private static void selectNative() {
    try {
      NativeMath.selectNativeProfile();
    } catch (IllegalStateException e) {
      check("select.native", false, e.getMessage());
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    check("select.native", NativeMath.isNativeProfile(), "selection did not latch");
    NativeMath.selectNativeProfile();
    check("select.idempotent", NativeMath.isNativeProfile(), "second select unset");
    System.out.println("info os.name=" + System.getProperty("os.name"));
    System.out.println("info os.version=" + System.getProperty("os.version"));
    System.out.println("info os.arch=" + System.getProperty("os.arch"));
    System.out.println("info java.version=" + System.getProperty("java.version"));
    String library = NativeMath.boundLibraryPath();
    check("select.library-provenance", library != null && !library.isEmpty()
        && PosixLibcLookup.libmCandidates().contains(library),
        "bound library=" + library);
    System.out.println("info library=" + library);
  }

  /** Phase 2: all 34 frozen symbols resolve to nonzero addresses. */
  private static void bindings() {
    boolean allBound = true;
    for (String row : FROZEN_TABLE) {
      String symbol = row.substring(0, row.indexOf(':'));
      long addr = NativeMath.symbolAddress(symbol);
      System.out.println("bind " + symbol + " 0x" + hx(addr));
      allBound &= addr != 0L;
    }
    check("bind.34-nonzero", allBound, "a symbol bound to address 0");
    boolean unknown = false;
    try {
      NativeMath.symbolAddress("exp$variant");
    } catch (IllegalArgumentException e) {
      unknown = true;
    }
    check("bind.unknown-rejected", unknown, "unknown symbol accepted");
    boolean tgammaUnknown = false;
    try {
      NativeMath.symbolAddress("tgamma");
    } catch (IllegalArgumentException e) {
      tgammaUnknown = true;
    }
    check("bind.tgamma-not-frozen", tgammaUnknown,
        "tgamma leaked into the frozen 34 table");
    check("bind.table-still-34",
        NativeMath.symbolTable().size() == 34
            && !NativeMath.symbolTable().contains("tgamma:f64:1"),
        "frozen table drifted: " + NativeMath.symbolTable());
  }

  /** Phase 3: one ordinary in-domain value per op per width; finite out. */
  private static void ordinaryValues() {
    DRow[] drows = {
      new DRow("expD", NativeMath::expDouble, D_ONE),
      new DRow("expm1D", NativeMath::expm1Double, D_ONE),
      new DRow("logD", NativeMath::logDouble, D_TWO),
      new DRow("log1pD", NativeMath::log1pDouble, D_ONE),
      new DRow("sinD", NativeMath::sinDouble, D_ONE),
      new DRow("cosD", NativeMath::cosDouble, D_ONE),
      new DRow("tanD", NativeMath::tanDouble, D_ONE),
      new DRow("asinD", NativeMath::asinDouble, D_HALF),
      new DRow("acosD", NativeMath::acosDouble, D_HALF),
      new DRow("atanD", NativeMath::atanDouble, D_ONE),
      new DRow("sinhD", NativeMath::sinhDouble, D_ONE),
      new DRow("coshD", NativeMath::coshDouble, D_ONE),
      new DRow("tanhD", NativeMath::tanhDouble, D_ONE),
      new DRow("asinhD", NativeMath::asinhDouble, D_ONE),
      new DRow("acoshD", NativeMath::acoshDouble, D_TWO),
      new DRow("atanhD", NativeMath::atanhDouble, D_HALF),
    };
    boolean dOk = true;
    for (DRow r : drows) {
      long out = r.op.apply(r.in);
      System.out.println("row ordinary " + r.name + " in=" + hx(r.in) + " out=" + hx(out));
      dOk &= dFinite(out);
    }
    long powD = NativeMath.powerDouble(D_TWO, D_THREE);
    System.out.println("row ordinary powD in=" + hx(D_TWO) + "," + hx(D_THREE)
        + " out=" + hx(powD));
    dOk &= dFinite(powD);
    check("ordinary.double-finite", dOk, "a double ordinary row is non-finite");

    FRow[] frows = {
      new FRow("expF", NativeMath::expFloat, F_ONE),
      new FRow("expm1F", NativeMath::expm1Float, F_ONE),
      new FRow("logF", NativeMath::logFloat, F_TWO),
      new FRow("log1pF", NativeMath::log1pFloat, F_ONE),
      new FRow("sinF", NativeMath::sinFloat, F_ONE),
      new FRow("cosF", NativeMath::cosFloat, F_ONE),
      new FRow("tanF", NativeMath::tanFloat, F_ONE),
      new FRow("asinF", NativeMath::asinFloat, F_HALF),
      new FRow("acosF", NativeMath::acosFloat, F_HALF),
      new FRow("atanF", NativeMath::atanFloat, F_ONE),
      new FRow("sinhF", NativeMath::sinhFloat, F_ONE),
      new FRow("coshF", NativeMath::coshFloat, F_ONE),
      new FRow("tanhF", NativeMath::tanhFloat, F_ONE),
      new FRow("asinhF", NativeMath::asinhFloat, F_ONE),
      new FRow("acoshF", NativeMath::acoshFloat, F_TWO),
      new FRow("atanhF", NativeMath::atanhFloat, F_HALF),
    };
    boolean fOk = true;
    for (FRow r : frows) {
      long out = r.op.apply(r.in);
      System.out.println("row ordinary " + r.name + " in=" + hx32(r.in)
          + " out=" + hx32(out));
      fOk &= fFinite(out) && (out >>> 32) == 0L;
    }
    long powF = NativeMath.powerFloat(F_TWO, F_THREE);
    System.out.println("row ordinary powF in=" + hx32(F_TWO) + "," + hx32(F_THREE)
        + " out=" + hx32(powF));
    fOk &= fFinite(powF) && (powF >>> 32) == 0L;
    check("ordinary.float-finite", fOk, "a float ordinary row is non-finite"
        + " or not zero-extended");
  }

  /** Phase 4: the four retained native rows, compared verbatim. */
  private static void retainedRows() {
    long exp1 = NativeMath.expDouble(D_ONE);
    System.out.println("row retained expD in=" + hx(D_ONE) + " out=" + hx(exp1)
        + " want=" + hx(R_EXP1));
    check("retained.expD1", exp1 == R_EXP1, "got " + hx(exp1));
    long expm11 = NativeMath.expm1Double(D_ONE);
    System.out.println("row retained expm1D in=" + hx(D_ONE) + " out=" + hx(expm11)
        + " want=" + hx(R_EXPM1_1));
    check("retained.expm1D1", expm11 == R_EXPM1_1, "got " + hx(expm11));
    long logf = NativeMath.logFloat(R_LOGF_IN);
    System.out.println("row retained logF in=" + hx32(R_LOGF_IN) + " out=" + hx32(logf)
        + " want=" + hx32(R_LOGF));
    check("retained.logF", logf == R_LOGF, "got " + hx32(logf));
    long tan = NativeMath.tanDouble(R_TAN_IN);
    System.out.println("row retained tanD in=" + hx(R_TAN_IN) + " out=" + hx(tan)
        + " want=" + hx(R_TAN));
    check("retained.tanD-2ulp", tan == R_TAN, "got " + hx(tan));
  }

  /** Phase 5: IEEE/C99-mandated exact edges and domain boundaries. */
  private static void exactEdges() {
    List<String> bad = new ArrayList<>();
    // Double exact rows.
    exact(bad, "expD", NativeMath::expDouble, D_PZERO, D_ONE);
    exact(bad, "expD", NativeMath::expDouble, D_NZERO, D_ONE);
    exact(bad, "expD", NativeMath::expDouble, D_PINF, D_PINF);
    exact(bad, "expD", NativeMath::expDouble, D_NINF, D_PZERO);
    exact(bad, "expm1D", NativeMath::expm1Double, D_PZERO, D_PZERO);
    exact(bad, "expm1D", NativeMath::expm1Double, D_NZERO, D_NZERO);
    exact(bad, "logD", NativeMath::logDouble, D_ONE, D_PZERO);
    exact(bad, "logD", NativeMath::logDouble, D_PZERO, D_NINF);
    exact(bad, "logD", NativeMath::logDouble, D_NZERO, D_NINF);
    exact(bad, "logD", NativeMath::logDouble, D_PINF, D_PINF);
    nan(bad, "logD", NativeMath::logDouble, D_NEG_ONE);
    nan(bad, "logD", NativeMath::logDouble, D_NINF);
    exact(bad, "log1pD", NativeMath::log1pDouble, D_PZERO, D_PZERO);
    exact(bad, "log1pD", NativeMath::log1pDouble, D_NZERO, D_NZERO);
    exact(bad, "log1pD", NativeMath::log1pDouble, D_NEG_ONE, D_NINF);
    nan(bad, "log1pD", NativeMath::log1pDouble, D_NEG_TWO);
    exact2(bad, "powD", NativeMath::powerDouble, D_ONE, D_QNAN_P, D_ONE);
    exact2(bad, "powD", NativeMath::powerDouble, D_NEG_ONE, D_PINF, D_ONE);
    exact2(bad, "powD", NativeMath::powerDouble, D_NEG_ONE, D_NINF, D_ONE);
    exact2(bad, "powD", NativeMath::powerDouble, D_TWO, D_PZERO, D_ONE);
    exact2(bad, "powD", NativeMath::powerDouble, D_QNAN_P, D_NZERO, D_ONE);
    exact2(bad, "powD", NativeMath::powerDouble, D_PZERO, D_PZERO, D_ONE);
    exact(bad, "sinD", NativeMath::sinDouble, D_PZERO, D_PZERO);
    exact(bad, "sinD", NativeMath::sinDouble, D_NZERO, D_NZERO);
    nan(bad, "sinD", NativeMath::sinDouble, D_PINF);
    exact(bad, "cosD", NativeMath::cosDouble, D_PZERO, D_ONE);
    exact(bad, "cosD", NativeMath::cosDouble, D_NZERO, D_ONE);
    nan(bad, "cosD", NativeMath::cosDouble, D_PINF);
    exact(bad, "tanD", NativeMath::tanDouble, D_PZERO, D_PZERO);
    exact(bad, "tanD", NativeMath::tanDouble, D_NZERO, D_NZERO);
    exact(bad, "asinD", NativeMath::asinDouble, D_PZERO, D_PZERO);
    exact(bad, "asinD", NativeMath::asinDouble, D_NZERO, D_NZERO);
    nan(bad, "asinD", NativeMath::asinDouble, D_TWO);
    exact(bad, "acosD", NativeMath::acosDouble, D_ONE, D_PZERO);
    nan(bad, "acosD", NativeMath::acosDouble, D_TWO);
    exact(bad, "atanD", NativeMath::atanDouble, D_PZERO, D_PZERO);
    exact(bad, "atanD", NativeMath::atanDouble, D_NZERO, D_NZERO);
    exact(bad, "sinhD", NativeMath::sinhDouble, D_PZERO, D_PZERO);
    exact(bad, "sinhD", NativeMath::sinhDouble, D_NZERO, D_NZERO);
    exact(bad, "sinhD", NativeMath::sinhDouble, D_PINF, D_PINF);
    exact(bad, "coshD", NativeMath::coshDouble, D_PZERO, D_ONE);
    exact(bad, "coshD", NativeMath::coshDouble, D_PINF, D_PINF);
    exact(bad, "tanhD", NativeMath::tanhDouble, D_PZERO, D_PZERO);
    exact(bad, "tanhD", NativeMath::tanhDouble, D_NZERO, D_NZERO);
    exact(bad, "tanhD", NativeMath::tanhDouble, D_PINF, D_ONE);
    exact(bad, "asinhD", NativeMath::asinhDouble, D_PZERO, D_PZERO);
    exact(bad, "asinhD", NativeMath::asinhDouble, D_NZERO, D_NZERO);
    exact(bad, "acoshD", NativeMath::acoshDouble, D_ONE, D_PZERO);
    nan(bad, "acoshD", NativeMath::acoshDouble, D_HALF);
    exact(bad, "atanhD", NativeMath::atanhDouble, D_PZERO, D_PZERO);
    exact(bad, "atanhD", NativeMath::atanhDouble, D_NZERO, D_NZERO);
    exact(bad, "atanhD", NativeMath::atanhDouble, D_ONE, D_PINF);
    exact(bad, "atanhD", NativeMath::atanhDouble, D_NEG_ONE, D_NINF);
    nan(bad, "atanhD", NativeMath::atanhDouble, D_TWO);
    // tgamma (cg007): exact factorials, signed-zero poles, nonfinite.
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_ONE, D_ONE);
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_TWO, D_ONE);
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_THREE, D_TWO);
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_FOUR, D_SIX_IN);
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_FIVE, D_24);
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_SIX_IN, D_120);
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_PZERO, D_PINF);
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_NZERO, D_NINF);
    exact(bad, "tgammaD", NativeMath::tgammaDouble, D_PINF, D_PINF);
    nan(bad, "tgammaD", NativeMath::tgammaDouble, D_NINF);
    nan(bad, "tgammaD", NativeMath::tgammaDouble, D_QNAN_P);
    nan(bad, "tgammaD", NativeMath::tgammaDouble, D_NEG_ONE);
    nan(bad, "tgammaD", NativeMath::tgammaDouble, D_NEG_TWO);
    // Float exact rows.
    fexact(bad, "expF", NativeMath::expFloat, F_PZERO, F_ONE);
    fexact(bad, "expF", NativeMath::expFloat, F_NZERO, F_ONE);
    fexact(bad, "expm1F", NativeMath::expm1Float, F_PZERO, F_PZERO);
    fexact(bad, "expm1F", NativeMath::expm1Float, F_NZERO, F_NZERO);
    fexact(bad, "logF", NativeMath::logFloat, F_ONE, F_PZERO);
    fexact(bad, "logF", NativeMath::logFloat, F_PZERO, F_NINF);
    fexact(bad, "logF", NativeMath::logFloat, F_NZERO, F_NINF);
    fnan(bad, "logF", NativeMath::logFloat, F_NEG_ONE);
    fexact(bad, "log1pF", NativeMath::log1pFloat, F_PZERO, F_PZERO);
    fexact(bad, "log1pF", NativeMath::log1pFloat, F_NZERO, F_NZERO);
    fexact(bad, "log1pF", NativeMath::log1pFloat, F_NEG_ONE, F_NINF);
    fexact2(bad, "powF", NativeMath::powerFloat, F_ONE, F_QNAN_P, F_ONE);
    fexact2(bad, "powF", NativeMath::powerFloat, F_NEG_ONE, F_PINF, F_ONE);
    fexact2(bad, "powF", NativeMath::powerFloat, F_NEG_ONE, F_NINF, F_ONE);
    fexact2(bad, "powF", NativeMath::powerFloat, F_TWO, F_PZERO, F_ONE);
    fexact(bad, "sinF", NativeMath::sinFloat, F_PZERO, F_PZERO);
    fexact(bad, "sinF", NativeMath::sinFloat, F_NZERO, F_NZERO);
    fnan(bad, "sinF", NativeMath::sinFloat, F_PINF);
    fexact(bad, "cosF", NativeMath::cosFloat, F_PZERO, F_ONE);
    fexact(bad, "tanF", NativeMath::tanFloat, F_PZERO, F_PZERO);
    fexact(bad, "tanF", NativeMath::tanFloat, F_NZERO, F_NZERO);
    fexact(bad, "asinF", NativeMath::asinFloat, F_PZERO, F_PZERO);
    fnan(bad, "asinF", NativeMath::asinFloat, F_TWO);
    fexact(bad, "acosF", NativeMath::acosFloat, F_ONE, F_PZERO);
    fnan(bad, "acosF", NativeMath::acosFloat, F_TWO);
    fexact(bad, "atanF", NativeMath::atanFloat, F_PZERO, F_PZERO);
    fexact(bad, "atanF", NativeMath::atanFloat, F_NZERO, F_NZERO);
    fexact(bad, "sinhF", NativeMath::sinhFloat, F_PZERO, F_PZERO);
    fexact(bad, "sinhF", NativeMath::sinhFloat, F_NZERO, F_NZERO);
    fexact(bad, "coshF", NativeMath::coshFloat, F_PZERO, F_ONE);
    fexact(bad, "tanhF", NativeMath::tanhFloat, F_PZERO, F_PZERO);
    fexact(bad, "tanhF", NativeMath::tanhFloat, F_NZERO, F_NZERO);
    fexact(bad, "tanhF", NativeMath::tanhFloat, F_PINF, F_ONE);
    fexact(bad, "asinhF", NativeMath::asinhFloat, F_PZERO, F_PZERO);
    fexact(bad, "asinhF", NativeMath::asinhFloat, F_NZERO, F_NZERO);
    fexact(bad, "acoshF", NativeMath::acoshFloat, F_ONE, F_PZERO);
    fnan(bad, "acoshF", NativeMath::acoshFloat, F_HALF);
    fexact(bad, "atanhF", NativeMath::atanhFloat, F_PZERO, F_PZERO);
    fexact(bad, "atanhF", NativeMath::atanhFloat, F_NZERO, F_NZERO);
    fexact(bad, "atanhF", NativeMath::atanhFloat, F_ONE, F_PINF);
    fexact(bad, "atanhF", NativeMath::atanhFloat, F_NEG_ONE, F_NINF);
    fnan(bad, "atanhF", NativeMath::atanhFloat, F_TWO);
    check("edge.exact", bad.isEmpty(), String.join("; ", bad));
  }

  /** Quiet-NaN payload rows: NaN-ness asserted, full bits printed. */
  private static void qnanRows() {
    List<String> bad = new ArrayList<>();
    nan(bad, "expD", NativeMath::expDouble, D_QNAN_P);
    nan(bad, "expD", NativeMath::expDouble, D_QNAN_N);
    nan(bad, "sinD", NativeMath::sinDouble, D_QNAN_P);
    nan(bad, "logD", NativeMath::logDouble, D_QNAN_P);
    nan(bad, "logD", NativeMath::logDouble, D_QNAN_N);
    long p1 = NativeMath.powerDouble(D_QNAN_P, D_TWO);
    System.out.println("row edge powD in=" + hx(D_QNAN_P) + "," + hx(D_TWO)
        + " out=" + hx(p1) + " want=nan");
    if (!dNan(p1)) {
      bad.add("powD(" + hx(D_QNAN_P) + ",2)=" + hx(p1));
    }
    long p2 = NativeMath.powerDouble(D_TWO, D_QNAN_N);
    System.out.println("row edge powD in=" + hx(D_TWO) + "," + hx(D_QNAN_N)
        + " out=" + hx(p2) + " want=nan");
    if (!dNan(p2)) {
      bad.add("powD(2," + hx(D_QNAN_N) + ")=" + hx(p2));
    }
    fnan(bad, "expF", NativeMath::expFloat, F_QNAN_P);
    fnan(bad, "logF", NativeMath::logFloat, F_QNAN_N);
    long p3 = NativeMath.powerFloat(F_QNAN_P, F_TWO);
    System.out.println("row edge powF in=" + hx32(F_QNAN_P) + "," + hx32(F_TWO)
        + " out=" + hx32(p3) + " want=nan");
    if (!fNan(p3)) {
      bad.add("powF(" + hx32(F_QNAN_P) + ",2)=" + hx32(p3));
    }
    check("edge.qnan-isnan", bad.isEmpty(), String.join("; ", bad));
  }

  /** Min-subnormal rows: honest 1-ulp disjunctions plus finite logs. */
  private static void subnormalRows() {
    List<String> bad = new ArrayList<>();
    long e = NativeMath.expDouble(D_MINSUB);
    System.out.println("row edge expD in=" + hx(D_MINSUB) + " out=" + hx(e));
    if (e != D_ONE && e != D_ONE + 1) {
      bad.add("expD(minsub)=" + hx(e));
    }
    long s = NativeMath.sinDouble(D_MINSUB);
    System.out.println("row edge sinD in=" + hx(D_MINSUB) + " out=" + hx(s));
    if (s != D_PZERO && s != D_MINSUB) {
      bad.add("sinD(minsub)=" + hx(s));
    }
    long l = NativeMath.logDouble(D_MINSUB);
    System.out.println("row edge logD in=" + hx(D_MINSUB) + " out=" + hx(l));
    if (!dFinite(l)) {
      bad.add("logD(minsub)=" + hx(l));
    }
    long fe = NativeMath.expFloat(F_MINSUB);
    System.out.println("row edge expF in=" + hx32(F_MINSUB) + " out=" + hx32(fe));
    if (fe != F_ONE && fe != F_ONE + 1) {
      bad.add("expF(minsub)=" + hx32(fe));
    }
    long fs = NativeMath.sinFloat(F_MINSUB);
    System.out.println("row edge sinF in=" + hx32(F_MINSUB) + " out=" + hx32(fs));
    if (fs != F_PZERO && fs != F_MINSUB) {
      bad.add("sinF(minsub)=" + hx32(fs));
    }
    long fl = NativeMath.logFloat(F_MINSUB);
    System.out.println("row edge logF in=" + hx32(F_MINSUB) + " out=" + hx32(fl));
    if (!fFinite(fl)) {
      bad.add("logF(minsub)=" + hx32(fl));
    }
    check("edge.subnormal", bad.isEmpty(), String.join("; ", bad));
  }

  /**
   * Signaling-NaN rows: printed observation-only. No assertions: no sNaN
   * corpus exists, and Java/FFM transport may quiet before libm sees the
   * bits, so any outcome here is data, never a verdict.
   */
  private static void snanRows() {
    int n = 0;
    n += snan2("powD", NativeMath::powerDouble, D_ONE, D_SNAN_P);
    n += snan2("powD", NativeMath::powerDouble, D_SNAN_P, D_PZERO);
    n += snan2("powD", NativeMath::powerDouble, D_SNAN_P, D_NZERO);
    n += snan2("powD", NativeMath::powerDouble, D_SNAN_P, D_ONE);
    n += snan1("logD", NativeMath::logDouble, D_SNAN_P);
    n += snan1("logD", NativeMath::logDouble, D_SNAN_N);
    n += snan1("log1pD", NativeMath::log1pDouble, D_SNAN_P);
    n += snan1("log1pD", NativeMath::log1pDouble, D_SNAN_N);
    n += fsnan2("powF", NativeMath::powerFloat, F_ONE, F_SNAN_P);
    n += fsnan2("powF", NativeMath::powerFloat, F_SNAN_P, F_PZERO);
    n += fsnan2("powF", NativeMath::powerFloat, F_SNAN_P, F_NZERO);
    n += fsnan2("powF", NativeMath::powerFloat, F_SNAN_P, F_ONE);
    n += fsnan1("logF", NativeMath::logFloat, F_SNAN_P);
    n += fsnan1("logF", NativeMath::logFloat, F_SNAN_N);
    n += fsnan1("log1pF", NativeMath::log1pFloat, F_SNAN_P);
    n += fsnan1("log1pF", NativeMath::log1pFloat, F_SNAN_N);
    System.out.println("snan observed " + n + " (no assertions)");
  }

  /** Repeated calls return identical bits (no hidden call state). */
  private static void stability() {
    long first = NativeMath.expDouble(D_ONE);
    boolean same = true;
    for (int i = 0; i < 200; i++) {
      same &= NativeMath.expDouble(D_ONE) == first;
    }
    check("stable.expD1", same && first == R_EXP1, "drifted to " + hx(first));
    long ffirst = NativeMath.powerFloat(F_TWO, F_THREE);
    boolean fsame = true;
    for (int i = 0; i < 200; i++) {
      fsame &= NativeMath.powerFloat(F_TWO, F_THREE) == ffirst;
    }
    System.out.println("row stable powF in=" + hx32(F_TWO) + "," + hx32(F_THREE)
        + " out=" + hx32(ffirst));
    check("stable.powF23", fsame, "drifted to " + hx32(ffirst));
  }

  private static void exact(List<String> bad, String name, D1 op, long in, long want) {
    long out = op.apply(in);
    System.out.println("row edge " + name + " in=" + hx(in) + " out=" + hx(out)
        + " want=" + hx(want));
    if (out != want) {
      bad.add(name + "(" + hx(in) + ")=" + hx(out) + " want " + hx(want));
    }
  }

  private static void exact2(
      List<String> bad, String name, D2 op, long x, long y, long want) {
    long out = op.apply(x, y);
    System.out.println("row edge " + name + " in=" + hx(x) + "," + hx(y)
        + " out=" + hx(out) + " want=" + hx(want));
    if (out != want) {
      bad.add(name + "(" + hx(x) + "," + hx(y) + ")=" + hx(out));
    }
  }

  private static void nan(List<String> bad, String name, D1 op, long in) {
    long out = op.apply(in);
    System.out.println("row edge " + name + " in=" + hx(in) + " out=" + hx(out)
        + " want=nan");
    if (!dNan(out)) {
      bad.add(name + "(" + hx(in) + ")=" + hx(out) + " want nan");
    }
  }

  private static void fexact(List<String> bad, String name, F1 op, long in, long want) {
    long out = op.apply(in);
    System.out.println("row edge " + name + " in=" + hx32(in) + " out=" + hx32(out)
        + " want=" + hx32(want));
    if (out != (want & 0xFFFFFFFFL)) {
      bad.add(name + "(" + hx32(in) + ")=" + hx32(out) + " want " + hx32(want));
    }
  }

  private static void fexact2(
      List<String> bad, String name, F2 op, long x, long y, long want) {
    long out = op.apply(x, y);
    System.out.println("row edge " + name + " in=" + hx32(x) + "," + hx32(y)
        + " out=" + hx32(out) + " want=" + hx32(want));
    if (out != (want & 0xFFFFFFFFL)) {
      bad.add(name + "(" + hx32(x) + "," + hx32(y) + ")=" + hx32(out));
    }
  }

  private static void fnan(List<String> bad, String name, F1 op, long in) {
    long out = op.apply(in);
    System.out.println("row edge " + name + " in=" + hx32(in) + " out=" + hx32(out)
        + " want=nan");
    if (!fNan(out)) {
      bad.add(name + "(" + hx32(in) + ")=" + hx32(out) + " want nan");
    }
  }

  private static int snan1(String name, D1 op, long in) {
    long out = op.apply(in);
    System.out.println("row snan " + name + " in=" + hx(in) + " out=" + hx(out));
    return 1;
  }

  private static int snan2(String name, D2 op, long x, long y) {
    long out = op.apply(x, y);
    System.out.println("row snan " + name + " in=" + hx(x) + "," + hx(y)
        + " out=" + hx(out));
    return 1;
  }

  private static int fsnan1(String name, F1 op, long in) {
    long out = op.apply(in);
    System.out.println("row snan " + name + " in=" + hx32(in) + " out=" + hx32(out));
    return 1;
  }

  private static int fsnan2(String name, F2 op, long x, long y) {
    long out = op.apply(x, y);
    System.out.println("row snan " + name + " in=" + hx32(x) + "," + hx32(y)
        + " out=" + hx32(out));
    return 1;
  }

  private interface Throwing {
    void run();
  }

  private static boolean refuses(Throwing t) {
    try {
      t.run();
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
    return false;
  }
}
